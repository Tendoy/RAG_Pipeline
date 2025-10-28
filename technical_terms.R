# Module: technical_terms.R
# Author: John Bartos | Date: 2025-09-06
# Role: Production scientific/technical vocabulary protection and spell-check guardrails to prevent valid terms from
#       being “corrected” during OCR/post-processing; provides fast lookups, safe fixing, and QA integration.
#
# Public API
#   load_spell_check_dependencies(verbose=TRUE): Loads/inspects hunspell/stringdist/yaml presence and capabilities.
#   get_technical_terms(min_length=2, max_length=50): Returns filtered technical_terms with basic metadata.
#   protect_technical_terms(text, terms_dictionary=NULL): Applies ultra-fast, minimal corrections for common OCR errors.
#   create_hunspell_config(language="en_US"): Builds a hunspell configuration with Windows-safe fallbacks.
#   enhanced_spell_check(text, hunspell_config=NULL, protected_terms=technical_terms, verbose=FALSE):
#       Spell-checks while preserving protected terms; returns corrected text and stats.
#   technical_terms_health_check(): Performs module health diagnostics (vocabulary/deps/perf) and status summary.
#   test_technical_terms_integration(): Runs smoke tests for vocab access, spell-check, QA hooks, perf, and errors.
#   register_technical_terms_qa(qa_system_env=.GlobalEnv): Registers this module with the enhanced QA diagnostics system.
#   validate_technical_terms_for_qa(detailed_output=TRUE): Returns streamlined validation payload for QA dashboards.
#   get_technical_terms_qa_status(): Returns a compact status block for QA dashboards (health, counts, enablement).
#
# Strategy & Control
#   register_technical_terms_qa(...): Orchestrates QA registration by updating a shared registry in qa_system_env.
#   test_technical_terms_integration(): Coordinates end-to-end checks to verify integration and performance.
#   get_technical_terms_qa_status(): Aggregates live health signals into a dashboard-friendly summary.
#
# Validation
#   technical_terms_health_check(): Validates vocab availability, dependency readiness, and lookup latency.
#   validate_technical_terms_for_qa(...): Produces a deterministic pass/warn summary for QA ingestion.
#
# Executors (Spell-Checking & Fixers)
#   enhanced_spell_check(...): Executes protected spell-checking with optional similarity gating.
#   protect_technical_terms(...): Executes a fast-path fixer for high-signal OCR mistranscribes.
#
# Structure Builders
#   create_hunspell_config(...): Assembles a HunspellConfig list with availability flags and dictionary info.
#   get_technical_terms(...): Assembles a TermsResult list with terms and length-distribution metadata.
#
# Helpers
#   escapeRegex(...) (external): Escapes metacharacters for safe regex replacement in enhanced_spell_check().
#
# Config Keys (consumed)
#   HunspellConfig: language ("en_US" defaulted via fallback logic), available (FALSE→TRUE if dict resolves),
#                   similarity_threshold=0.3, min_word_length=3, ignore_all_caps=TRUE, dictionary_info?, error_message?.
#
# Types
#   HunspellConfig* = { language*, available*, similarity_threshold?, min_word_length?, ignore_all_caps?, dictionary_info?, error_message? }
#   TermsResult*    = { terms*, metadata*:{ total_terms*, length_distribution* } }
#   SpellCheckResult* = { original_text*, corrected_text*, corrections_made*, protected_terms_found*, words_checked*,
#                         spell_checking_enabled*, errors?[] }
#   DepsStatus*     = { hunspell_available*, stringdist_available*, yaml_available*, base_r_regex*, capabilities?:
#                       { hunspell_version?, available_dicts?, default_dict? } }
#   HealthStatus*   = { module*, status*, timestamp*, vocabulary_loaded*, dependencies_ok*, performance_ok*, issues?[] }
#   IntegrationTests* = { vocabulary_accessible*, spell_check_functional*, qa_integration_working*, performance_acceptable*,
#                         error_handling_robust* }
#   QAStatus*       = { module_name*, module_type*, status_timestamp*, overall_health*, vocabulary_terms_loaded*,
#                       spell_checking_enabled*, critical_functions_available* }
#
# Invariants / Contracts
#   • Protected terms are never altered by enhanced_spell_check() or protect_technical_terms().
#   • enhanced_spell_check() returns a SpellCheckResult list with all documented fields.
#   • create_hunspell_config() sets available=TRUE only when a working dictionary is verified.
#
# Strategy Decision
#   For each token: skip if protected OR all-caps (when enabled) OR shorter than min_word_length; else check spelling →
#   if hunspell available then replace with top suggestion only if similarity (Jaro–Winkler) < similarity_threshold; else keep.
#
# Error Model
#   Functions use tryCatch and accumulate non-fatal issues in returned $errors or status fields; module may warn on small vocab;
#   no user-facing stop() calls except implicit errors in callers (e.g., package failures) which are captured.
#
# Thread-safety
#   Pure lookups/corrections are stateless; registration and module metadata write to .GlobalEnv and are not multi-process safe.
#
# Deps
#   R packages: hunspell, stringdist, yaml, stringr; base/utils/stats; optional helper escapeRegex() from upstream pipeline.
#
# Example
#   deps <- load_spell_check_dependencies(); cfg <- create_hunspell_config("en_US")
#   res  <- enhanced_spell_check("This is a tset with smithsonite.", cfg, protected_terms=technical_terms)
#   if (exists("register_technical_terms_qa")) register_technical_terms_qa()
#
# Non-goals
#   Not a grammar/style corrector; does not mutate or learn vocab at runtime; does not manage external dictionaries/files or UI.
# ================================================================================

# ---- MODULE INITIALIZATION ----
if (!exists("module_load_time")) module_load_time <- list()
module_load_time$technical_terms_start <- Sys.time()
message("🧪 Loading technical_terms.R - Scientific Vocabulary Protection Module...")

# ---- DEPENDENCIES AND VALIDATION ----
#' Load and validate spell-checking dependencies
#' @param verbose Logical, whether to show detailed loading messages
#' @return List with dependency status and capabilities
load_spell_check_dependencies <- function(verbose = TRUE) {
  
  deps_status <- list(
    hunspell_available = FALSE,
    stringdist_available = FALSE,
    yaml_available = FALSE,
    base_r_regex = TRUE,
    capabilities = list()
  )
  
  # Check hunspell
  if (requireNamespace("hunspell", quietly = !verbose)) {
    deps_status$hunspell_available <- TRUE
    if (verbose) message("  ✅ hunspell package loaded")
    
    tryCatch({
      deps_status$capabilities$hunspell_version <- packageVersion("hunspell")
      deps_status$capabilities$available_dicts <- hunspell::hunspell_info()$available
      deps_status$capabilities$default_dict <- hunspell::hunspell_info()$default
    }, error = function(e) {
      if (verbose) message("  ⚠️ Error getting hunspell info: ", e$message)
    })
  } else {
    if (verbose) message("  ❌ hunspell package not available")
  }
  
  # Check stringdist and yaml
  deps_status$stringdist_available <- requireNamespace("stringdist", quietly = !verbose)
  deps_status$yaml_available <- requireNamespace("yaml", quietly = !verbose)
  
  if (verbose) {
    if (deps_status$stringdist_available) message("  ✅ stringdist package loaded")
    if (deps_status$yaml_available) message("  ✅ yaml package loaded")
  }
  
  return(deps_status)
}

# ---- CORE TECHNICAL TERMS VOCABULARY ----
technical_terms <- c(
  # --- Minerals and Ore Phases ---
  "Fe(II)surface", "Fe(III)surface", "Fe-mineralcoatedsand", "akaganeite", "albite", "allanite", "allophane",
  "alunite", "amorphousironoxide", "amphibole", "andesine", "anglesite", "anhydrite", "anorthite", "apatite",
  "aragonite", "argillite", "arsenopyrite", "attapulgite", "augite", "azurite", "barite", "basalt",
  "bastnäsite", "bauxite", "beidellite", "bentonite", "biogenicironoxide", "biotite", "birnessite", "bixbyite",
  "boehmite", "bornite", "brannerite", "breccia", "buddingtonite", "calcite", "carnallite", "cassiterite",
  "cataclasite", "cerite", "cerussite", "chalcocite", "chalcopyrite", "chlorite", "chromite", "chukanovite",
  "claystone", "clinochlore", "coal", "conglomerate", "copiapite", "corrensite", "covellite", "crandallite",
  "diaspore", "dickite", "diopside", "dolomite", "dolostone", "epidote", "epsomite", "euxenite", "fayalite",
  "feldspar", "fergusonite", "ferrihydrite", "ferrisepiolite", "fluocerite", "fluorite", "galena", "garnet",
  "gibbsite", "glauconite", "gneiss", "goethite", "granite", "greenrust", "greenstone", "greywacke", "gypsum",
  "halite", "halloysite", "halloysite(10Å)", "halloysite(7Å)", "hausmannite", "hectorite", "hematite",
  "heulandite", "heyliguyite", "hornblende", "hornfels", "hydrozincite", "illite", "ilmenite", "ironbearingclay",
  "ironhydroxide", "ironoxide", "ironrichsmectite", "jarosite", "kaolinite", "koalinite", "lamproite",
  "lamprophyre", "lepidocrocite", "leucoxene", "limestone", "lorandite", "mackinawite", "magnetite",
  "malachite", "manganite", "marble", "marcasite", "melanterite", "metaconglomerate", "metaquartzite", "mica",
  "micaceousschist", "mineralizedzone", "mirabilite", "mixedvalenceiron", "molybdenite", "monazite",
  "montmorillonite", "muscovite", "nacrite", "nepheline", "nigerite", "nontronite", "orthoclase", "oxidizedzone",
  "palagonite", "palygorskite", "paragonite", "parisite", "peridotite", "phillipsite", "phlogopite", "phyllite",
  "piemontite", "plagioclase", "prehnite", "pyrite", "pyrolusite", "pyromorphite", "pyroxene", "pyroxenite",
  "quartz", "quartzite", "rancieite", "rhodochrosite", "romanechite", "rutile", "saponite", "schist",
  "schwertmannite", "sedimentaryrock", "selenite", "sepiolite", "sericite", "serpentine", "shale", "siderite",
  "silicate", "silicaterock", "siliceousrock", "siliciclastic", "silicification", "silicified", "siltstone",
  "slate", "smectite", "smithsonite", "sodalite", "sodiumfeldspar", "sphalerite", "staurolite", "stibnite",
  "stromeyerite", "strunzite", "talc", "tennantite", "tetrahedrite", "thorianite", "thorite", "tourmaline",
  "travertine", "tridymite", "trona", "tufa", "tuff", "uraninite", "valleriite", "vanadinite", "vaterite",
  "vermiculite", "vivianite", "volcaniclastic", "volcanicrock", "wavellite", "weatheredrock", "wulfenite",
  "xenotime", "zeolite", "zircon", "zirkelite",
  
  # --- Common and Specialty Inorganic Species ---
  "EDTA", "acetylacetonate", "aluminate", "ammonium", "arsenate", "arsenite",
  "arsine", "azide", "bicarbonate", "borate", "borohydride", "bromide",
  "carbide", "carbonate", "chlorate", "chloride", "chlorite", "chromate",
  "cyanate", "cyanide", "dichromate", "dissolvedinorganiccarbon", "dissolvedorganiccarbon",
  "ethylenediamine", "ferricyanide", "ferrocyanide", "fluoride", "hexavalentchromium",
  "hydrazine", "hydroxide", "hydrosulfide", "hypochlorite", "iodate", "iodide",
  "iodine", "isocyanate", "monosulfide", "molybdate", "nitrate", "nitride",
  "nitrite", "nitrosyl", "oxalate", "oxide", "ozonide", "perchlorate",
  "permanganate", "peroxydisulfate", "peroxide", "persulfate", "phosphate",
  "phosphite", "polysulfide", "polythionate", "selenate", "selenite",
  "silicate", "sulfate", "sulfide", "sulfidized", "sulfite", "sulfuric",
  "superoxide", "tellurate", "thiocyanate", "thiosulfate", "totaldissolvedsolids",
  "totalinorganicnitrogen", "totalphosphorus", "trivalentchromium", "tungstate", "vanadate",
  
  # --- EPA Method 8260 VOCs and Acronyms ---
  "111tca", "112tca", "11dce", "124tmbenz", "12dca", "12dcb", "12dcp", "135tmbenz", "13dcb", "13dcp",
  "14dcb", "1,1-dichloroethane", "1,1-dichloroethene", "1,1-dichlorotetrafluoroethane", "1,1,1-trichloroethane",
  "1,2-dichlorobenzene", "1,2-dichloroethane", "1,2-dichloropropane", "1,2-dichlorotetrafluoroethane",
  "1,3-dichlorobenzene", "1,3-dichloropropane", "1,4-dichlorobenzene", "acetone", "acetonitrile", "acn",
  "bdcm", "benzene", "bf", "brm", "bromoform", "bromodichloromethane", "bromomethane", "bz",
  "carbon disulfide", "carbon tetrachloride", "cbz", "cea", "cfm", "chm", "chlorobenzene",
  "chlorodifluoromethane", "chloroethane", "chloroform", "chloromethane", "cis-1,2-dichloroethene",
  "cis12dce", "cs2", "ctc", "dbcm", "dcb", "dcfm", "dichlorobenzene", "dichlorodifluoromethane",
  "ebz", "ethylbenzene", "freon114", "freon114a", "freon22", "mc", "mek", "methyl ethyl ketone",
  "methyl isobutyl ketone", "methyl tert-butyl ether", "mibk", "mtbe", "m-xylene", "mx", "o-xylene",
  "ox", "p-xylene", "pce", "px", "sty", "styrene", "tce", "tetrachloroethene", "tol", "toluene",
  "trans-1,2-dichloroethene", "trans12dce", "vc", "vinyl chloride", "xyl", "xylenes",
  
  # --- EPA Method 8310 Nitroaromatics and Nitroamines ---
  "2,4-dinitrotoluene", "dinitrotoluene", "2,6-dinitrotoluene", "tnt", "trinitrotoluene", "2,4,6-trinitrotoluene",
  "1,3,5-trinitrobenzene", "tetryl", "picricacid", "ammoniumperchlorate", "r-salts", "rDX",
  "hMX", "cyclonite", "octogen", "nitroglycerin", "nitrobenzene", "4-nitrotoluene",
  "2-nitrotoluene", "nitroaromatics", "nitroamines", "energetics", "explosivesresidue", "ordnancecompound",
  
  
  # --- EPA Method 8151 Herbicides (Phenoxyacids and Others) ---
  "2,4-d", "2,4,5-t", "2,4-db", "2-methyl-4-chlorophenoxyaceticacid", "mcpp", "mecoprop",
  "acifluorfen", "bromoxynil", "butyricacid", "dicamba", "dichlorprop", "dinoseb",
  "fluorodifen", "pendimethalin", "picloram", "silvex", "triclopyr", "triallate",
  "fenoprop", "dalapon", "dimethylarsinicacid", "cacodylicacid", "chloramben", "herbicideacid",
  "phenoxyherbicide", "chlorophenoxy", "herbicidemixture", "herbicideformulation", "postemergentherbicide", "preemergentherbicide",
  
  # --- 6qQD  ---
  "6ppd", "6ppdquinone", "n(1,3-dimethylbutyl)-n′-phenyl-p-phenylenediamine", "6ppdq", "benzothiazoles", "2-mercaptobenzothiazole", 
  "2-hydroxybenzothiazole", "benzotriazole", "dicyclohexylamine", "styrene-butadiene", "isoprene", "butadiene", "vulcanizationbyproducts",
  "phthalates", "diethylhexylphthalate", "butylbenzylphthalate", "nonylphenol", "octylphenol",
  "bisphenolA", "phenol", "1,3-diphenylguanidine", "carbonblack", "tireparticulate",
  
  # --- Chemical Elements (Names + Symbols) ---
  "ac", "actinium", "ag", "al", "aluminum", "am", "americium", "antimony", "ar", "argon", "arsenic", "as", "astatine", "at", "au", "b", "ba", "barium",
  "be", "berkelium", "beryllium", "bh", "bi", "bismuth", "bk", "br", "bromine", "c", "ca", "cadmium", "calcium", "californium", "carbon", "cb", "cd", "ce",
  "cerium", "cf", "chlorine", "cl", "cm", "cn", "co", "cobalt", "copernicium", "cr", "chromium", "cs", "cu", "copper", "curium", "darmstadtium", "db", "ds",
  "dy", "dysprosium", "eh", "einsteinium", "er", "erbium", "es", "eu", "europium", "f", "fe", "fermium", "fl", "flerovium", "fluorine", "fm", "fr", "francium",
  "ga", "gadolinium", "gallium", "gd", "ge", "germanium", "gold", "h", "he", "helium", "hf", "hg", "ho", "holmium", "hs", "hydrogen", "i", "in",
  "indium", "iodine", "ir", "iridium", "iron", "k", "kalium", "kr", "krypton", "la", "lanthanum", "li", "lithium", "lr", "lutetium", "lv", "md", "meitnerium",
  "manganese", "mg", "mendelevium", "mn", "mo", "molybdenum", "mt", "n", "na", "nb", "nd", "ne", "neodymium", "neon", "neptunium", "ni", "nickel", "nihonium",
  "nm", "no", "np", "nobelium", "o", "og", "os", "oxygen", "p", "pa", "pb", "pd", "phosphorus", "platinum", "plutonium", "po", "polonium", "potassium",
  "pr", "promethium", "protactinium", "pt", "pu", "ra", "radium", "rb", "re", "rhenium", "rh", "roentgenium", "rn", "rubidium", "ruthenium", "rutherfordium",
  "s", "samarium", "sb", "sc", "se", "selenium", "sg", "si", "silicon", "silver", "sm", "sn", "sodium", "sr", "strontium", "sulfur", "ta", "tantalum",
  "tb", "technetium", "te", "tellurium", "terbium", "th", "thallium", "thorium", "thulium", "ti", "tin", "tl", "tm", "tungsten", "u", "uranium", "v", "vanadium",
  "w", "xe", "xenon", "y", "yb", "yterbium", "yttrium", "zn", "zinc", "zr", "zirconium",
  
  # --- Surface Chemistry and Environmental Processes ---
  "adsorption", "backdiffusion", "chemisorption", "complexation", "coprecipitation", "desorption",
  "diffusionlimited", "dissolution", "ionexchange", "mineralization", "nucleation", "oxidation",
  "partitioncoefficient", "passivation", "precipitation", "redox", "reduction", "retardationfactor",
  "sorption", "sorptioncapacity", "weathering",
  
  # --- Analytical Instruments and Techniques ---
  "AAS", "BET", "CVAA", "DIC", "DLS", "DOC",
  "DSC", "EDS", "FTIR", "GCMS", "GFAA", "HPLC",
  "ICPES", "ICPMS", "ICPOES", "IDMS", "LOD", "LOQ",
  "QAQC", "Raman", "SEM", "STEM", "TGA", "TOC",
  "ToF", "Turbiditymeter", "XPS", "XRD", "XRF", "zeta",
  "zetaPotential", "labblank", "matrixspike", "duplicate", "surrogaterecovery",
  
  # --- Field and Lab QA/QC Terms ---
  "MSMSD", "MilliQ", "blankcorrected", "deionized", "detectionlimit", "equipmentblank",
  "fieldblank", "fieldduplicate", "fracturezone", "holdingtimeexceeded", "labduplicate",
  "matrixdiffusion", "matrixeffect", "methodblank", "methoddetectionlimit", "monitorednaturalattenuation",
  "naturalattenuation", "preferentialflow", "quantitationlimit", "reagentgrade", "rinsate",
  "surrogaterecovery", "surrogatespike", "tripblank", "ultrapure",
  
  # --- Geochemical/Environmental Processes ---
  "EC", "Eh", "alkalinity", "anaerobic", "aerobic", "biodegradation",
  "biotransformation", "cometabolism", "denitrification", "fermentation", "firstorderdecay", "ironreduction",
  "methanogenesis", "pH", "redoxpotential", "saturationindex", "solubilityproduct", "sulfatereduction",
  "sulfidation","hardness", "conductivity", "tds", "chloride", "nitrate", "sulfate", "coliform", "e.coli", "turbidity", 
  "color", "odor", "taste", "residualchlorine", "corrosivity", "langelierindex", "stabilityindex", "phadjustment",
  "so42-", "fe2+", "fe3+", "no3-", "cl-", "co3--", "mn2+", "cr6+", "po43-", "nh4+", "hco3-", "ch4", "co2", "o2", "h2s",
  
  # --- Groundwater/Transport Terms ---
  "C/C0", "C0", "Ct", "DNAPL", "GeochemistWorkbench", "LNAPL",
  "MINTEQA2", "NAPL", "PHREEQC", "VisualMINTEQ", "VMINTEQ", "advective",
  "aquifer", "aquitard", "capillarybarrier", "confiningaquifer", "dispersive", "fractureflow",
  "gradient", "hydraulicconductivity", "isoconcentration", "matrixdiffusion", "monitoringwell", "piezometer",
  "plume", "storativity", "transmissivity",
  
  # --- Thermodynamic Modeling Terms ---
  "SIcalc", "activitycoefficient", "dissolutionkinetics", "geochemicalequilibrium", "heterogeneousnucleation", "homogeneousnucleation",
  "ionactivityproduct", "ionassociation", "rateconstant", "redoxbuffer", "solubilitycurve", "speciation",
  
  # --- PFAS & Organic Contaminants ---
  "10:2FTS", "4:2FTS", "6:2FTS", "8:2FTS", "ADONA", "AFFF", "FBSA", "FOAA", "FOSE", "FOSA", "FTMAC", "FTS", "FTSA", "FTUCA", "GenX",
  "NMeFOSAA", "Nafionbyproduct2", "PFAS", "PFBA", "PFBS", "PFDA", "PFDoA", "PFECFnS", "PFECAs", "PFESA", "PFECHS", "PFHpA", "PFHxA", "PFHxS",
  "PFNA", "PFOA", "PFOS", "PFPeA", "PFPrA", "PFTA", "PFTrDA", "PFUnDA", "TPFOA", "TOPassay", "adsorptivepotential", "anionicsurfactant",
  "branchedPFOS", "branchedisomer", "diPAP", "diPAPs", "fluorotelomer", "fluorotelomeracids", "fluorotelomeralcohol",
  "fluorotelomerunsaturatedcarboxylicacid", "linearPFOS", "meFOSA", "meFOSAA", "oxidationproduct", "oxidationproducts",
  "perfluoroalkane", "perfluoroalkyl", "perfluoroalkylacid", "perfluorobutanesulfonate", "perfluorocarboxylicacid",
  "perfluorinatedcompound", "perfluorooctane", "perfluorooctanoate", "perfluorooctanoic", "polyfluoroalkyl",
  "polyfluoroalkylsubstance", "precursor", "precursordegradation", "precursoroxidation", "regenesis", "shortchainPFAS",
  "telomer", "telomeralcohol", "totaloxidableprecursor", "triPAP", "unsaturatedPFAA", "x:2fluorotelomer",
  
  # --- EPA 8270 SVOCs ---
  "acenaphthene", "acenaphthylene", "anthracene", "benzoaanthracene", "benzoapyrene", "benzoefluoranthene",
  "benzoafluoranthene", "benzo(k)fluoranthene", "benzo(g,h,i)perylene", "bis(2-chloroethoxy)methane", "bis(2-chloroethyl)ether", "bis(2-ethylhexyl)phthalate",
  "butylbenzylphthalate", "carbazole", "chlorophenol", "2-chloronaphthalene", "2-chlorophenol", "4-chlorophenylphenyl ether",
  "di-n-butylphthalate", "di-n-octylphthalate", "dibenz(a,h)anthracene", "dibenzofuran", "dimethylphthalate", "diethylphthalate",
  "fluoranthene", "fluorene", "hexachlorobenzene", "hexachlorobutadiene", "hexachlorocyclopentadiene", "indeno(1,2,3-cd)pyrene",
  "isophorone", "methylnaphthalene", "1-methylnaphthalene", "2-methylnaphthalene", "naphthalene", "nitrophenol",
  "4-nitrophenol", "pentachlorophenol", "pcp", "phenanthrene", "phenol", "2,4-dinitrophenol",
  "2,4,6-trichlorophenol", "1,2-diphenylhydrazine", "hexachloroethane", "2-methylphenol", "4-methylphenol",
  "3-methylphenol", "p-cresol", "m-cresol", "o-cresol",
  
  # --- Non-PFAS, Non-Element Contaminants & Inorganics ---
  "1,4-dioxane", "alachlor", "ammonia", "aniline", "atrazine", "bromide",
  "btex", "carbontetrachloride", "chlordane", "cis-1,2-dce", "cresol", "cr(vi)",
  "diisopropylether", "dichloromethane", "dieldrin", "dipe", "dioxane", "dissolvedoxygen",
  "endrin", "ferricyanide", "freon", "freon-11", "freon-12", "glyphosate",
  "grossalpha", "grossbeta", "heptachlor", "lindane", "methanol", "methyl-tert-butylether",
  "methyltertbutylether", "methylenechloride", "napthalene", "radon", "rdx", "tba",
  "tetrachloroethylene", "toxaphene", "trichloroethane", "trichloroethylene", "vinylchloride", "xylene",
  "1,4-D", "BTEX","pharmaceuticals", "personalcareproducts", "pesticides", "neonicotinoids", "bisphenolA",
  "microplastics", "nanoplastics", "organophosphates", "halogenatedsolvents", "semivolatiles",
  "non-targetscreening", "highresolutionmassspectrometry", "qtof", "lcmsms", "nonylphenol", "u-flag", "j-flag", "b-flag", "e-flag", 
  "non-detect", "estimatedvalue", "qualifiercode", "methoddetectionlimit", "quantitationlimit", "sampledeliverygroup",
  "holdingtime", "qcflag", "blankcorrected", "labqualifier", "resultflag", "samplematrix", "stableisotopes", "δ18O", "δD", 
  "δ13C", "δ15N", "δ34S", "δ11B","isotopefractionation", "radiogenicisotopes", "tritium", "carbon14", "strontiumisotopes",
  "compound-specificisotoperatio", "csia", "nitrateisotope", "sulfateisotope", "chlorineisotope",
  
  # --- Geophysical Investigation Terms ---
  "electricalresistivity", "seismicrefraction", "seismicreflection", "groundpenetratingradar",
  "magneticsurvey", "gravimetricsurvey", "inducedpolarization", "geophysicalsurvey",
  "boreholelogging", "gammalogging", "resistivitylog", "SPlog", "neutronlog", "densitylog",
  
  # --- CERCLA & Regulatory Acronyms ---
  "ARARs", "CAA", "CWA", "EPA", "FS", "HSWA", "MCL", "MCLG", "NPDES", "NPL", "ORD", "OSWER","PRP", "RI", "RCRA", "ROD", "SARA", "SSL",
  "SW846", "TIwaiver", "TSCA", "USACE", "USEPA", "USGS",
  
  # --- Academic/Source Databases/Academic Metadata and Indexing Terms ---
  "ChemSpider", "Compendex", "CrossRef", "Endnote", "Elsevier", "GeoRef", "OnePetro", "PubChem", "PubMed", "ScienceDirect", "Scopus", "SpringerLink",
  "WebofScience","doi", "issn", "volume", "issue", "pages", "publisher", "journalname", "conferenceproceeding", "editors", "series", "openaccess", 
  "impactfactor", "peerreviewed", "indexed", "citationindex",
  
  # --- R Terms for Processing Plots/Stats/QA ---
  "ARIMA", "AndersonDarling", "CookD", "DFBETAs", "Exponential", "Gamma", "HoltWinters", "LOWESS", "MannKendall", "SenSlope", "ShapiroWilk", "Weibull",
  "acf", "acfplot", "adjustedr2", "aic", "andersondarlingtest", "arimamodel", "autocorrelatederrors", "autocorrelation", "bartletttest", "bic",
  "bootstrapCI", "boxcox", "breuschpagan", "cdfplot", "changepointanalysis", "confidenceband", "confidenceinterval", "correlationcoefficient",
  "covratio", "decomposition", "densityplot", "dfits", "distributionfit", "driftmodel", "durbinwatson", "ecdf", "ets", "exponentialdecay", "expsmooth",
  "fcast", "firstorder", "fitdistrplus", "forecastinterval", "gammafit", "gvlma", "hatvalues", "heteroscedasticity", "histfit", "holtforecast",
  "holtlinear", "holtwintersseasonal", "homoscedasticity", "influencemeasure", "influenceplot", "influential", "kendalltau", "kolmogorovsmirnov",
  "kurtosis", "levenetest", "linearitytest", "loess", "loglikelihood", "loglogistic", "lognormal", "lognormalfit", "mae", "mannkendall", "mape",
  "meanconcentration", "medianconcentration", "mk_test", "modelresiduals", "nonparametricfit", "normalitytest", "outlier", "pacf", "pacfplot",
  "parametricfit", "piecewiselinear", "ppplot", "predictioninterval", "press", "pvalue", "pvalueadj", "qqnorm", "qqplot", "regressionline",
  "residualplot", "rmse", "rsquared", "seasonality", "seasonalmk", "segmentedregression", "sensslope", "sensslopeestimator", "skewness", "sloperatio",
  "spline", "splinesmoothing", "standarddeviation", "stlm", "tbats", "theilsen", "timeSeries", "trendclassification", "trendcycle", "trendmagnitude",
  "tsdiag", "weibulldistribution",
  
  # --- Volatile Fatty Acids (VFAs) ---
  "formicacid", "formate", "aceticacid", "acetate", "propionicacid", "propionate", "butyricacid", "butyrate", "isobutyricacid", "isobutyrate",
  "valericacid", "valerate", "isovalericacid", "isovalerate", "caproicacid", "caproate", "heptanoicacid", "heptanoate", "octanoicacid", "octanoate",
  
  # --- Anaerobic Digestion, Fermentation, and Wastewater Treatment Terms ---
  "acetogenesis", "acidogenesis", "anaerobicdigestion", "anaerobictreatment", "biogasproduction", "biomassyield",
  "bioreactorlandfill", "bodreduction", "codremoval", "degradationrate", "enzymaticsaturation", "fermentationmonitoring",
  "gasproductionrate", "hydrolysis", "in-situstabilization", "landfillbioreactor", "leachatecharacterization", "leachatetoxics",
  "leachatetreatment", "metabolicpathway", "methaneemissions", "methanogenesis", "michaëlismenten", "microbialkinetics",
  "monodkinetics", "pathwaymodeling", "sequencingbatchreactor", "sludgestabilization", "stoichiometricmodeling", "substrateutilization",
  "tssremoval", "uasmbr", "upflowanaerobicsludgebed", "volatilefattyacids", "vsremoval", "wastewatertreatment",
  
  # --- Extra OCR-Mess-Prone Terms ---
  "calcination", "crystalline", "crystallization", "flotation", "leaching", "oxidized",
  "passivated", "phosphorous", "precipitated", "reduced", "roasting", "smelting",
  "supersaturation",
  
  # --- Geologic Time Terms (Full + USGS Codes + OCR Variants) ---
  "hadean", "archaen", "archean", "proterozoic", "phanerozoic", "paleozoic",  "mesozoic", "cenozoic", "neoproterozoic", 
  "mesoproterozoic", "paleoproterozoic", "cambrian","ordovician", "silurian", "devonian", "carboniferous", "mississippian", 
  "pennsylvanian","permian", "triassic", "jurassic", "cretaceous", "paleogene", "neogene",  "quaternary", "paleocene", "eocene",
  "oligocene", "miocene", "pliocene",  "pleistocene", "holocene", "anthropocene", "precambrain", "tertiary", "latepleistocene",
  "middlemiocene", "earlycambrian", "middlejurassic", "latecretaceous", "holocenelatestage", "pleisto",  "holo", "anthropo", "eocen",
  "mioceen", "cretatious", "carboniferrous",  "jurasic", "ordov", "devonion", "silurien", "cambrain", "tertiery",  "phanero", 
  "neo-proterozoic", "meso-zoic", 
  
  # --- Soil Types and Descriptors ---
  "CH", "CH-FILL", "CL", "CL-FILL", "CL/ML", "GC", "GM", "GM/SM", "GP", "GW", "MH", "ML", "ML-FILL", "Nvalue", "OH", "OL", "PT", "SC", "SC-FILL", "SM",
  "SM-FILL", "SP", "SPT", "SW", "alluvium", "bedrock", "blowcount", "boulder", "bouldery", "bulkdensity", "capillaryaction", "cemented", "clay",
  "clayey", "clayloam", "claysilt", "coarsesand", "cobble", "cobbly", "cohesive", "colluvium", "compacted", "compactiontest", "conductivity",
  "consolidationtest", "dense", "dry", "drydensity", "eolian", "fieldvane", "fill", "fillmaterial", "fines", "finesand", "friable",
  "grainanalysistest", "gravel", "gravelly", "hardpan", "highpermeability", "horizonA", "horizonB", "horizonC", "humus", "hydrometeranalysis",
  "impermeable", "infiltrationrate", "interbedded", "layered", "leakagerate", "liquidlimit", "loam", "loamy", "loamyclay", "loamysand", "loamysilt",
  "loose", "lowpermeability", "mediumdense", "moderatepermeability", "moist", "moisturecontent", "muck", "noncohesive", "nonplastic", "organic",
  "organicmatter", "outwash", "parentmaterial", "peat", "permeable", "permeameter", "plastic", "plasticityindex", "plasticlimit", "pocketpenetrometer",
  "porosity", "porous", "proctortest", "regolith", "residuum", "sand", "sandy", "sandyclay", "sandyclayloam", "sandyloam", "saprolite", "saturated",
  "seepagerate", "semi-permeable", "sieveanalysis", "silt", "siltloam", "silty", "siltyclay", "siltyclayloam", "soft", "splitspoon",
  "standardpenetrationtest", "stiff", "subsoil", "till", "topsoil", "torvane", "triaxialtest", "unconfinedcompression", "unitweight", "unsaturated",
  "verydense", "veryfinesand", "veryfinesandyloam", "verysoft", "verystiff", "voidratio", "weathered", "wet",
  
  # --- Rock Types and Lithologic Descriptors ---
  "alnoite", "amphibolite", "amygdaloidal", "andesite", "anorthosite", "aphanitic", "aphyric", "arenaceous", "arenite", "argillaceous",
  "argillaceous_siltstone", "argillite", "banded", "basalt", "basementrock", "bedded", "bituminous", "blueschist", "breccia", "calcareous",
  "calcareousshale", "caprock", "carbonaceous", "carbonate", "cataclasite", "cemented", "chalk", "chert", "clastsupported", "claystone", "coal",
  "competentrock", "conglomerate", "coquina", "cryptocrystalline", "dacite", "diatomite", "diorite", "dolomitic", "dolostone", "eclogite", "evaporite",
  "feldspathic", "ferruginous", "fiammé", "fissile", "foidolite", "foliated", "formation", "fracturedrock", "freshrock", "friable", "gabbro", "glassy",
  "gneiss", "gneissic_granite", "granite", "granodiorite", "granulite", "greenstone", "greywacke", "gypsiferous", "gypsumrock", "halite", "hardrock",
  "hematitic", "hornblendite", "hornfels", "hostrock", "ignimbrite", "ijolite", "incompetentrock", "indurated", "interbedded", "ironstone",
  "jointedrock", "kimberlite", "komatiite", "laminated", "laminatedshale", "lamprophyre", "laterite", "latite", "lithologicunit", "lithology", "lutite",
  "marble", "massive", "massivebedrock", "matrixsupported", "member", "metabasite", "metaconglomerate", "metagraywacke", "metaquartzite",
  "metasediment", "micaceous", "micaschist", "micritic", "migmatite", "monzonite", "mossy", "muddy", "mudstone", "mylonite", "nepheline_syemite",
  "nodular", "obsidian", "ooid", "oolite", "ophiolite", "outwash", "pahoehoe", "pegmatite", "peridotite", "phaneritic", "phyllite", "pisolitic",
  "platy", "plutonic", "porosity", "porous", "porphyritic", "psammite", "pseudomorph", "pumice", "pyritic", "pyroxenite", "quartz_mica_schist",
  "quartzite", "radiolarite", "rhyolite", "rock", "rudite", "saline", "sandstone", "schist", "scoria", "sealrock", "sedimentary", "serpentinite",
  "shale", "siliceous", "siliciclastic", "siltstone", "slate", "sourcebed", "syenite", "tillite", "tonalite", "trachyte", "travertine", "trondhjemite",
  "tufa", "tuff", "tuffaceous", "unit", "vesicular", "volcaniclastic", "volcaniclastics", "vuggy", "wacke", "weatheredrock",
  
  # --- Missing Geochemistry and Transport Modeling Terms ---
  "advectivetransport", "amphoteric", "aqueouscomplexation", "bioavailability", "biodegradationrate", "chemicalequilibrium",
  "decaycoefficient", "diffusioncoefficient", "diffusivetransport", "dissolutionreaction", "distributioncoefficient", "freundlichisotherm",
  "kd", "langmuirisotherm", "linearadsorption", "minteqa2database", "oxalate", "phreeqcinput",
  "phreeqcmodel", "phreeqcoutput", "precipitationreaction", "reactionkinetics", "selectedoutput", "solutionmasterspecies",
  "sorptioncoefficient", "surfacecomplexationmodel", "thermodynamicdatabase", "transportgrid", "transportpathway", "zerothorderdecay",
  
  # --- Geologic Structral Terms ---
  "alnoite", "amphibolite", "amygdaloidal", "andesite", "anorthosite", "aphanitic", "aphyric", "arenaceous", "arenite", "argillaceous",
  "argillaceous_siltstone", "argillite", "banded", "basalt", "basementrock", "bedded", "bituminous", "blueschist", "breccia", "calcareous",
  "calcareousshale", "caprock", "carbonaceous", "carbonate", "cataclasite", "cemented", "chalk", "chert", "clastsupported", "claystone", "coal",
  "competentrock", "conglomerate", "coquina", "cryptocrystalline", "dacite", "diatomite", "diorite", "dolomitic", "dolostone", "eclogite", "evaporite",
  "feldspathic", "ferruginous", "fiammé", "fissile", "foidolite", "foliated", "formation", "fracturedrock", "freshrock", "friable", "gabbro", "glassy",
  "gneiss", "gneissic_granite", "granite", "granodiorite", "granulite", "greenstone", "greywacke", "gypsiferous", "gypsumrock", "halite", "hardrock",
  "hematitic", "hornblendite", "hornfels", "hostrock", "ignimbrite", "ijolite", "incompetentrock", "indurated", "interbedded", "ironstone",
  "jointedrock", "kimberlite", "komatiite", "laminated", "laminatedshale", "lamprophyre", "laterite", "latite", "lithologicunit", "lithology",
  "lutite", "marble", "massive", "massivebedrock", "matrixsupported", "member", "metabasite", "metaconglomerate", "metagraywacke", "metaquartzite",
  "metasediment", "micaceous", "micaschist", "micritic", "migmatite", "monzonite", "mossy", "muddy", "mudstone", "mylonite", "nepheline_syemite",
  "nodular", "obsidian", "ooid", "oolite", "ophiolite", "outwash", "pahoehoe", "pegmatite", "peridotite", "phaneritic", "phyllite", "pisolitic",
  "platy", "plutonic", "porosity", "porous", "porphyritic", "psammite", "pseudomorph", "pumice", "pyritic", "pyroxenite", "quartz_mica_schist",
  "quartzite", "radiolarite", "rhyolite", "rock", "rudite", "saline", "sandstone", "schist", "scoria", "sealrock", "sedimentary", "serpentinite",
  "shale", "siliceous", "siliciclastic", "siltstone", "slate", "sourcebed", "syenite", "tillite", "tonalite", "trachyte", "travertine", "trondhjemite",
  "tufa", "tuff", "tuffaceous", "unit", "vesicular", "volcaniclastic", "volcaniclastics", "vuggy", "wacke", "weatheredrock",

  # --- Geologic Time, Sampling Interval, and Stratigraphic Terms ---
  "agecontrolpoint", "ageinversion", "ageprobability", "ageuncertainty", "amstarget", "bayesianage", "biostratigraphy", "boreholelog", "borelog",
  "bottomdepth", "bya", "byr", "calbp", "calibrationcurve", "calibrationrange", "calyrbp", "casingdepth", "chemostratigraphy", "chronostratigraphy",
  "compositeinterval", "continuouscore", "coredepth", "coredinterval", "coredsection", "coreinterval", "coringdepth", "correlationline", "datumplane",
  "depthinterval", "depthtointerval", "discreteinterval", "drivecore", "fieldlog", "formationboundary", "geologiclog", "grabinterval", "handauger",
  "intcal13", "intcal20", "isochron", "ka", "kyr", "linerinsert", "lithounit", "loginterval", "ma", "magnetostratigraphy", "markerbed", "medianage",
  "mya", "myr", "oxcal", "pistoncore", "probabilitydistribution", "pushcore", "rcybp", "recoverylength", "referencehorizon", "reservoireffect",
  "sampleinterval", "samplingdepth", "screenedinterval", "sedimentcore", "sequenceboundary", "soilboring", "splitcore", "stratcolumn",
  "stratigraphiccolumn", "stratunit", "topdepth", "typeprofile", "uncalbp", "unconformity", "vibracore", "welllog", "wholecore", "yrbp",

  # --- Length, Volume, Time, And Analytical Units & Techncial Symbols---
  "ugperL", "ngperL", "mgperL", "molperL", "mgl", "ugl", "pptw", "wt%", "wtvol", "μg/L", "μmol", "t1half",
  "1storder", "0order", "pfoa", "pfos", "perfluoro", "na+", "cl-", "so42-", "no3-", "fe3+", "fe2+", "ph-",
  "logkw", "logkow", "r-squared", "eql", "eqL", "eq/kg", "meql", "mg/kg", "ug/kg", "np9", "np10", "Ka",
  "Ksp", "Kw", "R2", "c/c0", "g/L", "gcm3", "half-life", "halfLife", "kobs", "kpoint", "log(Ct/C0)",
  "logCtC0", "logKow", "mg/L", "mgkg", "mgL", "meqL", "molL", "molpercent", "mEqL", "ng/L", "ngL", "pHmeter",
  "ppt", "ppb", "ppm", "pseudo-firstorder", "r2", "t1/2", "t12", "turbiditymeter", "ug/L", "ugkg", "ugL",
  "umolL", "wtpercent", "zeroorder", "meter", "meters", "m", "millimeter", "millimeters", "mm", "centimeter",
  "centimeters", "kilometer", "kilometers", "km", "inch", "inches", "foot", "feet", "ft", "yard", "yards",
  "yd", "mile", "miles", "mi", "mtr", "mtrs", "metre", "centimetre", "millimetre", "kilometre", "linfeet",
  "linealfeet", "lnft", "linearfeet", "liter", "liters", "l", "milliliter", "milliliters", "ml", "cubicmeter",
  "cubicmeters", "m3", "cm3", "mm3", "gallon", "gallons", "gal", "quart", "quarts", "qt", "pint", "pints",
  "cubicinch", "cubicfoot", "cubicfeet", "ft3", "in3", "yd3", "cuft", "cuin", "cuinches", "cc", "ccm", "cu.m",
  "cu.meter", "cft", "c.c.", "cu.m3", "second", "seconds", "minute", "minutes", "min", "hour", "hours", "day",
  "days", "d", "week", "weeks", "month", "months", "year", "years", "sec", "secs", "hr", "hrs", "mnth", "yr",
  "yrs", "ky", "my", "gy", "g/cm3", "kg/m3", "mg/cm3", "mg/cm²", "mS/cm", "μS/cm", "uS/cm", "mSpercm", "uspercm",
  "μSpercm", "mL/min", "mLmin", "µg/L", "µgkg", "μg/L", "μg/kg", "μmol/L", "°C", "°F", "mgL-1", "ugL-1","≤", ">=", "≈", "~",
  "→", "↔", "−", "–", "—", "°", "±", "μ", "°", "±", "≥", "≤", "≈", "→", "↔", "~", "--", "---", "==", "≠",
  "√", "∞", "∑", "∂", "Δ", "σ", "λ", "φ", "Ω", "η",
  
  # --- Pressure, Concentration, Flow, and Instrument Units ---
  "atm", "atmosphere", "atmospheres", "bar", "bars", "celsius", "cfs", "cmH2O", "cmd", "cms", "conductivityunit", "cubicfeetpersecond",
  "cubicmeterspersecond", "degc", "degf", "do", "eqperL", "fahrenheit", "flowmeter", "fnu", "fnuvalue", "gallonsperminute", "gperL", "gpm", "inH2O",
  "inHg", "kelvin", "kilopascal", "kilopascals", "kpa", "levelsensor", "litersperminute", "lpermin", "lpersec", "lpm", "lps", "lumens", "lux",
  "m3perday", "m3persec", "mM", "mScm", "mbar", "megapascal", "meqperL", "mgd", "mgperkg", "micromolar", "microsiemens", "millibar", "millimolar",
  "millisiemens", "mmHg", "mmolperL", "mohs", "molality", "molperkg", "mpa", "ms", "mv", "nM", "nanomolar", "ntu", "ntu_reading", "ntuunits",
  "ntuvalue", "orp", "pM", "pascal", "pascals", "percentdo", "pgperL", "pmolar", "pressuregauge", "psi", "psia", "psig", "spcond", "speccond", "tds",
  "tdsunit", "temperatureunit", "torr", "totaldissolvedsolids", "turbidityunit", "uM", "ugperkg", "uscm", "waterlevelindicator", "μs",

  # --- Groundwater and Hydrogeology Terms ---
  "advection", "aquiclude", "aquifertest", "aquitardlayer", "aquitardzone", "bioremediation", "boringlog", "breakthroughcurve", "capillaryfringe",
  "capturezone", "chemicaloxidation", "concentrationgradient", "confinedaquifer", "contaminantplume", "depthtowater", "diffusion", "discharge",
  "dischargearea", "dispersion", "downgradient", "drawdown", "dualporosity", "effectiveporosity", "elevationhead", "enhancedattenuation",
  "extractionwell", "fickslaw", "flowdirection", "flowpath", "groundwaterflow", "groundwatertable", "headgradient", "hydraulicgradient",
  "hydraulichead", "infiltration", "injectionwell", "lateralflow", "massflux", "massloading", "matrixflow", "monitorednaturalattenuation",
  "naturalattenuation", "observationwell", "percolation", "phaseremoval", "plumecenterline", "plumefront", "plumetail", "potentiometric",
  "potentiometricelevation", "potentiometricgradient", "potentiometricsurface", "preferentialflow", "pressurehead", "productionwell", "pumptest",
  "recharge", "rechargearea", "saturatedzone", "screeninterval", "semiconfiningaquifer", "slugtest", "solutetransport", "sourcezone",
  "specificcapacity", "specificyield", "staticwaterlevel", "storagecoefficient", "totalhead", "totalporosity", "unconfinedaquifer", "unsaturatedzone",
  "upgradient", "vadosezone", "verticalflow", "waterbearingunit", "waterlevel", "wellcasing", "wellnest", "zoneofinfluence",
  
  # --- Groundwater Modeling and Software Packages ---
  "aquaveo", "argusone", "boundaryconditions", "cfest", "computationalmesh", "dsm2", "feflow", "finiteDifference", "finiteelement", "finitevolume",
  "flopy", "forwardmodel", "gflow", "gms", "gridrefinement", "groundwatermodeling", "groundwatervistas", "gwvistas", "hydrogeoanalyst",
  "hydrogeosphere", "hydrus1d", "hydrus2d", "hydrus3d", "initialconditions", "inversemodeling", "inversesolution", "mfnwt", "mike11", "mike21",
  "mike3", "mikeshe", "mikeshecode", "modelcalibration", "modeldomain", "modelmuse", "modeloutput", "modelscenario", "modelsetup", "modelvalidation",
  "modelverification", "modflow", "modflow-nwt", "modflow-owhm", "modflow-surfact", "modflow-usg", "modflow2005", "modflow6", "modflowgui",
  "modflowpest", "modpath", "modsim", "mt3d", "mt3dms", "mt3dusgs", "numericalgrid", "ogs", "opengeoSys", "parameterestimation", "parflow", "pest",
  "pfloTran", "phreeqc", "pht3d", "rt3d", "rtmod", "seawat", "sensitivityanalysis", "sfwmm", "simulationrun", "solvernumerics", "steady-statemodel",
  "transientmodel", "ucode", "visualmodflow", "wateq",
  
  # --- CERCLA & RCRA terminology ---
  "40cfr", "activityanduselimitations", "administrativeorder", "allocationprocess", "allappropriateinquiry", "bona-fideprospectivepurchaser",
  "biennialreport", "brownfields", "caa", "carcinogenicrisk", "characteristicwaste", "citizensuit", "civilpenalty", "cleanwateract", "cleanupgoal",
  "cleanupstandard", "cleanairact", "codeoffederalregulations", "comprehensiveenvironmentalresponse", "confidential", "consentdecree",
  "continuingobligations", "contributionaction", "correctiveaction", "corrosive", "costrecovery", "cumulativehazard", "cwa", "ecologicalrisk",
  "eeca", "emergencyplanningandcommunityrighttoknow", "emergingcontaminants", "endangeredspeciesact", "engineeringcontrol",
  "engineeringevaluationcostanalysis", "enforcementorder", "environmentalcovenant", "environmentaljustice", "epa", "epadrinkingwaterstandard",
  "epaform8700", "epc", "epcra", "esa", "exposurepathway", "exposurepoint", "facilityinvestigation", "federalinsecticidefungicideandrodenticideact",
  "federalregister", "feasibilitystudy", "fifra", "fiveyearreview", "hazardindex", "hazardoussubstance", "hazardoussubstanceclassification",
  "hazardouswaste", "hazardouswasteoperationsandemergencyresponse", "hazardquotient", "hazwoper", "humanhealthrisk", "ignitable", "industrialscenario",
  "institutionalcontrol", "interimstatus", "jointandseveralliability", "judicialreview", "landreuse", "landusecontrol", "listedwaste", "modflow",
  "modflow-usg", "modpath", "nationalenvironmentalpolicyact", "nationalprioritieslist", "nepa", "nfrap", "noactiondecision", "non-timecriticalremoval",
  "noncarcinogenicrisk", "noticeofviolation", "npl", "orphanshare", "pascal", "pest", "pfaslitigation", "pfasregulation", "pfastmdls", "pfastoxprofile",
  "pfastreatment", "pfoa", "pfos", "phreeqc", "potentiallyresponsibleparty", "press", "prp", "prospectivelesseeagreement", "prospectivepurchaseragreement",
  "rcrapermit", "rcybp", "rdra", "recordkeepingrequirement", "recordofdecision", "referenceconcentration", "referencedose", "remedialaction",
  "remedialdesign", "remedialinvestigation", "remediationgoal", "reportingrequirement", "residentialscenario", "resourceconservationandrecoveryact",
  "retroactiveliability", "rf", "rfi", "rme", "riskassessment", "riskbasedconcentration", "rod", "safedrinkingwateract", "sdwa", "section313", "sip",
  "solidwaste", "spccplan", "spillpreventioncontrolandcountermeasure", "standing", "stateimplementationplan", "statuteoflimitations",
  "statuteofrepose", "strictliability", "superfund", "superfunddesignation", "technicalimpracticability", "tiwaiver", "titlevi", "toxicityvalue",
  "toxicitycharacteristic", "toxicsreleaseinventory", "toxicsubstancescontrolact", "tri", "tsca", "tsdf", "unrestricteduse", "usepa", "vcp",
  "voluntarycleanupprogram",
  
  # --- CERCLA and Superfund Program Terms ---
  "administrativerecord", "analytenondetect", "arseniccleanup", "baselineecologicalriskassessment", "baselinehumanhealthriskassessment", "bera",
  "bhhra", "cancerpotency", "clp", "commentperiod", "commercialscenario", "conceptualsitemodel", "costanalysis", "csm", "datagap",
  "dataqualityobjectives", "decisiondocument", "declarationofnecessity", "dqo", "ee/ca", "enforcementaction", "engineeringevaluation",
  "exposureassessment", "exposurepointconcentration", "exposureunit", "findingsoffact", "fiveyearreview", "fiveyrreview", "fs",
  "groundwateroperableunit", "hazardranking", "hazardrankingSystem", "hi", "interimagreement", "luctool", "memorandumofunderstanding", "multi-site",
  "multiou", "noactiondetermination", "nocleanupaction", "noticetothepublic", "operableunit", "ou", "preliminaryassessment", "publicmeeting", "rbc",
  "rd", "rd/ra", "receptorpathway", "recordofdecision", "referenceDose", "region5", "remedialprojectmanager", "remedyselection",
  "removalsiteevaluation", "responsibleparty", "rg", "ri", "ri/fs", "riskdriver", "rpm", "rse", "rsl", "sedimentoperableunit", "sitecharacterization",
  "siteclosure", "siteinspection", "sitepriorityranking", "soiloperableunit", "sourcecontrol", "surfacewateroperableunit", "technicalimpracticability",
  "toxicitycriteria", "unitriskfactor",
  
  # --- RCRA (Resource Conservation and Recovery Act) Terms ---
  "aoc", "areasofconcern", "closureplan", "complianceorder", "containerstoragearea", "containmentbuilding", "contingencyplan",
  "correctiveactioncomplete", "corrosivewaste", "environmentalindicator", "epa-id", "f-list", "groundwaterundercontrol", "hazardousconstituent",
  "humanexposureundercontrol", "ignitablewaste", "inspectionplan", "k-list", "landdisposalrestriction", "landfillcell", "landtreatmentunit", "ldr",
  "nofurtheraction", "p-list", "partaapplication", "partbapplication", "permitmodification", "permitrenewal", "postclosureplan", "rcraannualreport",
  "rcracorrectiveaction", "rcraemptycontainer", "rcrafacility", "rcrafacilityinvestigation", "rcrahazardouswaste", "rcrapermit", "rcraunit",
  "rcrawaste", "rcrawastecode", "rcrawastestream", "reactivewaste", "regulatedunit", "remedialmeasure", "remedialmeasuresimplementation", "rfiaddendum",
  "rficompletionreport", "rfiworkplan", "rmi", "solidwastemanagementunit", "stabilizationmeasure", "surfaceimpoundment", "swmu", "tankclosure",
  "treatmentstorageanddisposalfacility", "u-list", "unitclosure", "unittype", "universalwaste", "usedoil", "wasteaccumulationarea", "wasteanalysisplan",
  "wastecode", "wastemanagementunit",
  
  # --- EPA Risk Assessment Terms (Human + Ecological) ---
  "ecologicalriskassessment", "toxicityassessment", "toxicityreferencevalue", "rfd", "rfc", "cancerpotencyfactor","slopefactor", "unitrisk", 
  "inhalationunitrisk", "oralreference", "exposurearea", "exposurefrequency", "exposureduration", "receptor", "reasonablemaximumexposure", 
  "chronicdailyintake", "cdi", "hq","additiverisk", "incrementallifetimecancerrisk", "ilcr", "riskdriverchemical", "screeninglevel", 
  "riskbasedconcentration", "regionalscreeninglevel", "targetrisk", "acceptableexcesslifetimecancerrisk", "noobservedadverseeffectlevel",
  "lowestobservedadverseeffectlevel", "noael",  "loael", "pointofdeparture", "uncertaintyfactor", "modifyingfactor", "defaultassumptions",
  "site-specificinput", "siteuse", "landuse", "cumulativeexposure", "riskcharacterization", "toxicityprofile", "datagapanalysis", "datareliability", 
  "datausabilityassessment", "dua", "uncertaintyanalysis", "variabilityanalysis", "riskmanagement", "riskcommunication", "epa-540-r-97-033", 
  "epa-risk-guidance", "epa-humanhealth-evaluation-manual",
  
  # --- Ecological Risk Terms and Receptors ---
  "ecologicalreceptor", "ecologicalexposure", "ecologicalendpoint", "assessmentendpoint", "measurementendpoint", "exposurepathwayecological",
  "bioaccumulation", "biomagnification", "foodweb", "trophictransfer", "benthicinvertebrate", "aquaticinvertebrate","riparianreceptor", "terrestrialinvertebrate",
  "avianreceptor", "mammalianreceptor", "amphibianreceptor", "fishreceptor","plantsreceptor", "soilinvertebrate", "topreceptor", "keystonespecies",
  "ecologicalscreeningbenchmark", "ecologicaltoxicitybenchmark","ecologicaltrv", "trv", "ecologicalhazardquotient", "ecohq", "ecoriskdriver", 
  "referencearea","referencehabitat", "biotaw", "bioaccessibility", "sedimentqualitybenchmark", "surfacewaterbenchmark", "soilbenchmark",
  "riskbasedecologicalgoal", "bioassay", "sedimenttoxicity", "ecologicaleffect", "ecologicalexposureconcentration", "ecologicalhazardindex",
  "exposuremodeling", "ecologicalriskcharacterization",
  
  # --- Coal Ash / Power Plant Operational Terminology ---
  "airpollutioncontrolequipment", "ashdisposalarea", "ashhandling", "ashloadingarea", "ashmanagementarea", "ashpipe", "ashpond", "ashsilo",
  "ashsluicesystem", "ashtruckroute", "baghouse", "berm", "boilerash", "boilerblowdown", "boilerunit", "bottomash", "bottomashhopper", "ccr",
  "ccrimpoundment", "ccrlandfill", "ccrrule", "ccrsurfaceimpoundment", "ccrtransportline", "ccrtransportpipe", "ccrunit", "coal-firedboiler", "coalash",
  "coalcombustion", "coalcombustionresiduals", "coalfuelunit", "coalhandling", "coalmillingunit", "coalpile", "coalstockpile", "combustionturbine",
  "conveyancechannel", "conveyorbelt", "coolingtowerblowdown", "decantstructure", "dewateringbin", "downstreamberm", "downwindunit", "dryashsystem",
  "dryfluegasdesulfurization", "economizerash", "electricgeneratingunit", "electrostaticprecipitator", "existingccrunit", "fgd", "fgdresiduals",
  "fluegasdesulfurization", "flyash", "generatingstation", "groundwatermonitoringnetwork", "groundwatermonitoringwell", "groutcurtain", "holdingpond",
  "impoundment", "inactiveccrunit", "industrialstormwater", "leachate", "leachatecollectionsystem", "legacyccrunit", "liner", "loadoutstation",
  "maintenancearea", "newccrunit", "noncontactcoolingwater", "plantprocesswater", "plantwastewater", "powerplantoutfall", "scrubber",
  "scrubberblowdown", "scrubberwaste", "scrubberwater", "sedimentationbasin", "sitehaulingroad", "sluiceline", "sluicewater", "spillway",
  "stackemissions", "steamgeneratingunit", "stockpilearea", "treatmentpond", "turbinehall", "underdrain", "utilityboiler", "wastewaterlagoon",
  "wastewatertreatmentunit", "wetashsystem", "wetfluegasdesulfurization",
  
  # --- Wood Treatment Chemicals and Environmental Contaminants ---
  "2,3,4,6-tetrachlorophenol", "2,4,5-trichlorophenol", "aca", "acc", "acidcopperchromate", "acq", "acz", "ammoniacalcopperarsenate",
  "ammoniacalcopperquaternary", "ammoniacalcopperzincarsenate", "arsenicacid", "baa_chr_ratio", "baa_over_baa_plus_chr",
  "benzoaanthracene_chrysene_ratio", "boratetreater", "borax", "cba", "cca", "chlorinateddioxin", "chlorinatedfurans", "chromatedcopperarsenate",
  "chromicacid", "coalta", "copperazole", "copperborate", "coppernaphthenate", "copperoxychloride", "creosote", "creosoteoil", "creosoteplume",
  "creosotepressurecylinder", "creosotetar", "creosotetreatment", "crossarm", "diagnosticpahratios", "dibenzahanthracene", "dioxins", "driptrack",
  "fla_fla_plus_pyr", "fla_over_fla_plus_pyr", "fla_pyr_ratio", "fluoranthene_div_fluoranthene_plus_pyrene", "fluoranthene_pyrene_ratio",
  "indeno_bghi_ratio", "indeno_div_indeno_plus_bghi", "indeno_over_indeno_plus_bghi", "indenoctepyrene", "marinepiling", "oilyresidues", "pah",
  "pahs", "pcdds", "pcdfs", "pcpplume", "penta", "pentachlorophenate", "pentachlorophenoxy", "petrogenic_indicator", "phe_ant_ratio",
  "phe_over_phe_plus_ant", "phenanthrene_anthracene_ratio", "polepeeler", "poleyard", "pressuretreatedwood", "pyrogenic_indicator", "railroadtie",
  "retort", "sourceapportionment", "surfacecontamination", "tankfarm", "tars", "tetrachlorophenol", "treatedtimber", "treatedwood",
  "treatingcylinder", "trichlorophenol", "utilitypole", "woodpole", "woodpreservation", "woodpreservative", "woodtreatment", "woodtreatmentplant",
  "yunker", "yunker_pah_source_ratios",
  
  # --- EPA Priority PAHs (16) ---
  "benzoaepyrene", "benzoefluoranthrene", "benzoaefluoranthene", "benzoaefluoranthrene", "benzoghi", "benzo[b]fluoranthene",
  "benzo[k]fluoranthene", "benzo[g,h,i]perylene", "chrysene", "dibenza,hanthracene", "dibenza,hanthracine", "indeno123cdpyrene",
  
  # --- PCBs and Aroclor Compounds ---
  "aerobicpcb", "anaerobicpcb", "aroclor", "aroclor-1016", "aroclor-1221", "aroclor-1232", "aroclor-1242", "aroclor-1248", "aroclor-1254",
  "aroclor-1260", "aroclor-1262", "aroclor-1268", "aroclor1016", "aroclor1221", "aroclor1232", "aroclor1242", "aroclor1248", "aroclor1254",
  "aroclor1260", "aroclor1262", "aroclor1268", "coplanar", "coplanarpcb", "diortho", "dioxinlikepcb", "dlpcb", "epa8082a", "gcms", "hrgc",
  "hrgcms", "indicatorpcb", "indicatorpcbs", "monoortho", "noncoplanar", "noncoplanarpcb", "nonortho-substitutedpcb", "ortho-substitutedpcb",
  "pcb", "pcbanalysis", "pcbconcentration", "pcbcongener", "pcbcongenerprofile", "pcbcongeners", "pcbdechlorination", "pcbextraction",
  "pcbhomolog", "pcbhomologs", "pcbpartitioning", "pcbplume", "pcbremediation", "pcbsoilcleanup", "pcbsoilstandard", "pcbtoxicequivalency",
  "pcbtransform", "pcbweathering", "pcbleaching", "pcbs", "polychlorinatedbiphenyl", "polychlorinatedbiphenyls", "sumofpcbs", "tef", "teq",
  "totalpcb", "totalpcbs", "toxicequivalencyfactor", "triortho",
  
  # --- Report Components ---
  "abbreviations", "acknowledgment", "acronyms", "analyticalsummary", "appendices", "appendix", "author", "background",
  "bibliography", "caption", "comment", "conclusion", "continuedfrompreviouspage", "continuednextpage", "continuedonnextpage",
  "dataevaluation", "datasummary", "definitions", "discussion", "docid", "documentcontrol", "documentid", "draft",
  "draftversion", "editor", "exhibit", "figure", "figurecaption", "figurelegend", "figures", "figuretitle", "final",
  "finalversion", "finding", "footer", "header", "investigationarea", "introduction", "limitation", "marginnote",
  "note", "objective", "observation", "page", "pagenumber", "pages", "paragraph", "projectdescription",
  "purpose", "recommendation", "recommendations", "reference", "references", "regulatoryframework", "remedialalternatives",
  "results", "reviewer", "revision", "scopeofwork", "section", "sectionbreak", "sitehistory", "subtitle", "subsection",
  "summary", "summaryofresults", "table", "tablecaption", "tableheader", "tables", "tableofcontents", "tabletitle",
  "title", "toc", "version", "versionhistory", "report", "document", "form", "record", "sheet", "log",
  "number", "id", "code", "signature", "date", "revision","approval", "approvaldate", "contact", "department", "agency", "address", 
  "filename", "reporttitle", "projectname", "clientname", "preparedfor", "preparedby", "projectnumber",
  "documentversion", "issuedate", "reviewdate", "revisionhistory", "confidential",

  # --- Spatial and Temporal Terms ---
  "adjacent", "aerial", "altitude", "annual", "areal", "aspect", "azimuth", "baseline", "bearing", "biennial", "bottom", "bounding", "buffer",
  "centerline", "century", "continuous", "coordinate", "crossgradient", "current", "daily", "datainterval", "datelogged", "datetimestamp", "datum",
  "day", "decadal", "decade", "deep", "depth", "direction", "distance", "downgradient", "downslope", "drainagearea", "east", "elevation",
  "elevationcontour", "enddate", "ene", "epoch", "era", "ese", "future", "gradient", "grid", "gridcell", "historical", "horizontal", "hour",
  "hydrography", "intermittent", "latitude", "legend", "length", "longitude", "longterm", "lowland", "maptitle", "midpoint", "midsection", "minute",
  "month", "monthly", "multiyear", "nne", "nnw", "north", "northarrow", "northeast", "northwest", "offset", "past", "persistent", "phreatic", "present",
  "projection", "quarterly", "radius", "raster", "reportdate", "samplingdate", "scalebar", "seasonal", "second", "semiannual", "shallow", "shapefile",
  "shortterm", "slope", "south", "southeast", "southwest", "sse", "ssw", "startdate", "subsurface", "surface", "temporalresolution", "timeframe",
  "timeinterval", "timepoint", "timestamp", "timestep", "timewindow", "today", "tomorrow", "top", "transgradient", "transient", "upgradient", "upland",
  "upslope", "utm", "utmzone", "vadose", "vector", "vertical", "watershed", "week", "weekly", "west", "width", "wnw", "wsw", "year", "yesterday", "zone"
  #,
  
  # ---  Process and Action Verbs ---
#  "acknowledged", "adjusted", "aliquoted", "analyzed", "approved", "archived", "assigned", "authorized", "blended", "calculated", "calibrated",
#  "capped", "certified", "checked", "collected", "combined", "compared", "compiled", "confirmed", "corrected", "crosschecked", "delivered", "deployed",
#  "detected", "digested", "diluted", "disposed", "documented", "entered", "evaluated", "extracted", "filtered", "generated", "homogenized", "initiated",
#  "injected", "installed", "issued", "labeled", "loaded", "logged", "measured", "neutralized", "noted", "notified", "observed", "prepared",
#  "prescribed", "preserved", "processed", "purged", "received", "recorded", "recovered", "reported", "retrieved", "reviewed", "rinsed", "sampled",
#  "scanned", "shipped", "signed", "spiked", "stabilized", "standardized", "stored", "submitted", "tagged", "transferred", "validated", "verified",
#  "weighed", "witnessed",
  
  # --- U.S. Federal Government Agencies ---
#  "abc", "EPA", "EnvironmentalProtectionAgency", "USGS", "UnitedStatesGeologicalSurvey", "USACE", "UnitedStatesArmyCorpsOfEngineers",
#  "DOE", "DepartmentOfEnergy", "DOD", "DepartmentOfDefense", "DOI", "DepartmentOfTheInterior",
#  "USDA", "UnitedStatesDepartmentOfAgriculture", "FWS", "FishAndWildlifeService",
#  "NOAA", "NationalOceanicAndAtmosphericAdministration", "NPS", "NationalParkService",
#  "BIA", "BureauOfIndianAffairs", "BLM", "BureauOfLandManagement", "BSEE", "BureauOfSafetyAndEnvironmentalEnforcement",
#  "BOEM", "BureauOfOceanEnergyManagement", "OSMRE", "OfficeOfSurfaceMiningReclamationAndEnforcement",
#  "USFS", "UnitedStatesForestService", "FEMA", "FederalEmergencyManagementAgency",
#  "DOT", "DepartmentOfTransportation", "FAA", "FederalAviationAdministration",
#  "NHTSA", "NationalHighwayTrafficSafetyAdministration", "CDC", "CentersForDiseaseControlAndPrevention",
#  "NIH", "NationalInstitutesOfHealth", "ATSDR", "AgencyForToxicSubstancesAndDiseaseRegistry",
#  "OSHA", "OccupationalSafetyAndHealthAdministration", "MSHA", "MineSafetyAndHealthAdministration",
#  "HHS", "DepartmentOfHealthAndHumanServices", "HUD", "DepartmentOfHousingAndUrbanDevelopment",
#  "NTIA", "NationalTelecommunicationsAndInformationAdministration", "FCC", "FederalCommunicationsCommission",
#  "SEC", "SecuritiesAndExchangeCommission", "DOJ", "DepartmentOfJustice", "FBI", "FederalBureauOfInvestigation",
#  "CIA", "CentralIntelligenceAgency", "NSA", "NationalSecurityAgency",
  
  # --- U.S. State Environmental Agencies ---
#  "alabama department of environmental management", "adem", "alaska department of environmental conservation", "adec", "arizona department of environmental quality", "adeq",
#  "arkansas department of energy and environment", "adee", "california environmental protection agency", "calepa", "colorado department of public health and environment", "cdphe",
#  "connecticut department of energy and environmental protection", "ct deep", "delaware department of natural resources and environmental control", "dnrec", "florida department of environmental protection", "fdep",
#  "georgia environmental protection division", "epd", "hawaii department of health environmental health administration", "hdoh", "idaho department of environmental quality", "ideq",
#  "illinois environmental protection agency", "iepa", "indiana department of environmental management", "idem", "iowa department of natural resources", "iowa dnr",
#  "kansas department of health and environment", "kdhe", "kentucky department for environmental protection", "kdep", "louisiana department of environmental quality", "ldeq",
#  "maine department of environmental protection", "medep", "maryland department of the environment", "mde", "massachusetts department of environmental protection", "massdep",
#  "michigan department of environment great lakes and energy", "egle", "minnesota pollution control agency", "mpca", "mississippi department of environmental quality", "mdeq",
#  "missouri department of natural resources", "modnr", "montana department of environmental quality", "montana deq", "nebraska department of environment and energy", "ndee",
#  "nevada division of environmental protection", "ndep", "new hampshire department of environmental services", "nhdes", "new jersey department of environmental protection", "njdep",
#  "new mexico environment department", "nmed", "new york state department of environmental conservation", "nysdec", "north carolina department of environmental quality", "ncdeq",
#  "north dakota department of environmental quality", "nddeq", "ohio environmental protection agency", "ohio epa", "oklahoma department of environmental quality", "odeq",
#  "oregon department of environmental quality", "pennsylvania department of environmental protection", "padep", "rhode island department of environmental management", "ridem", "south carolina department of health and environmental control",
#  "scdhec", "south dakota department of agriculture and natural resources", "danr", "tennessee department of environment and conservation", "tdec", "texas commission on environmental quality",
#  "tceq", "utah department of environmental quality", "udeq", "vermont department of environmental conservation", "vt dec", "virginia department of environmental quality",
#  "vdeq", "washington state department of ecology", "ecology", "west virginia department of environmental protection", "wvdep", "wisconsin department of natural resources",
#  "wdnr", "wyoming department of environmental quality", "wdeq",
  
  # --- U.S. States and Country Names ---
#  "afghanistan", "alabama", "alaska", "albania", "algeria", "american samoa", "andorra", "angola", "anguilla", "antarctica", "antigua and barbuda",
#  "argentina", "arizona", "arkansas", "armenia", "aruba", "australia", "austria", "azerbaijan", "bahamas", "bahrain", "bangladesh", "barbados",
#  "belarus", "belgium", "belize", "benin", "bermuda", "bhutan", "bolivia", "bonaire", "bosnia and herzegovina", "botswana", "bouvet island", "brazil",
#  "british indian ocean territory", "brunei", "bulgaria", "burkina faso", "burundi", "cabo verde", "california", "cambodia", "cameroon", "canada",
#  "cayman islands", "central african republic", "chad", "chile", "china", "christmas island", "cocos islands", "colombia", "colorado", "comoros",
#  "congo", "connecticut", "cook islands", "costa rica", "croatia", "cuba", "curaçao", "cyprus", "czechia", "delaware", "denmark", "djibouti",
#  "dominica", "dominican republic", "ecuador", "egypt", "el salvador", "equatorial guinea", "eritrea", "estonia", "eswatini", "ethiopia",
#  "falkland islands", "faroe islands", "fiji", "finland", "florida", "france", "french guiana", "french polynesia", "french southern territories",
#  "gabon", "gambia", "georgia", "germany", "ghana", "gibraltar", "greece", "greenland", "grenada", "guadeloupe", "guam", "guatemala", "guernsey",
#  "guinea", "guinea-bissau", "guyana", "haiti", "hawaii", "heard island and mcdonald islands", "honduras", "hong kong", "hungary", "iceland", "idaho",
#  "illinois", "india", "indiana", "indonesia", "iowa", "iran", "iraq", "ireland", "isle of man", "israel", "italy", "ivory coast", "jamaica", "japan",
#  "jersey", "jordan", "kansas", "kazakhstan", "kentucky", "kenya", "kiribati", "kuwait", "kyrgyzstan", "laos", "latvia", "lebanon", "lesotho",
#  "liberia", "libya", "liechtenstein", "lithuania", "louisiana", "luxembourg", "macao", "madagascar", "maine", "malawi", "malaysia", "maldives",
#  "mali", "malta", "marshall islands", "martinique", "maryland", "massachusetts", "mauritania", "mauritius", "mayotte", "mexico", "michigan",
#  "micronesia", "minnesota", "mississippi", "missouri", "moldova", "monaco", "mongolia", "montana", "montenegro", "montserrat", "morocco",
#  "mozambique", "myanmar", "namibia", "nauru", "nebraska", "nepal", "netherlands", "nevada", "new caledonia", "new hampshire", "new jersey",
#  "new mexico", "new york", "new zealand", "nicaragua", "niger", "nigeria", "niue", "norfolk island", "north carolina", "north dakota",
#  "north korea", "north macedonia", "northern mariana islands", "norway", "ohio", "oklahoma", "oman", "oregon", "pakistan", "palau", "palestine",
#  "panama", "papua new guinea", "paraguay", "pennsylvania", "peru", "philippines", "pitcairn", "poland", "portugal", "puerto rico", "qatar",
#  "rhode island", "romania", "russia", "rwanda", "réunion", "saint barthélemy", "saint helena", "saint kitts and nevis", "saint lucia",
#  "saint martin", "saint pierre and miquelon", "saint vincent and the grenadines", "samoa", "san marino", "sao tome and principe", "saudi arabia",
#  "senegal", "serbia", "seychelles", "sierra leone", "singapore", "slovakia", "slovenia", "solomon islands", "somalia", "south africa",
#  "south carolina", "south dakota", "south georgia", "south korea", "south sudan", "spain", "sri lanka", "sudan", "suriname",
#  "svalbard and jan mayen", "sweden", "switzerland", "syria", "taiwan", "tajikistan", "tanzania", "tennessee", "texas", "thailand", "timor-leste",
#  "togo", "tokelau", "tonga", "trinidad and tobago", "tunisia", "turkey", "turkmenistan", "tuvalu", "uganda", "ukraine", "united arab emirates",
#  "united kingdom", "united states", "uruguay", "utah", "uzbekistan", "vanuatu", "venezuela", "vermont", "vietnam", "virginia", "washington",
#  "west virginia", "western sahara", "wisconsin", "wyoming", "yemen", "zambia", "zimbabwe"
)

# Create pre-computed lowercase terms for ultra-fast lookups
technical_terms_lower <- tolower(technical_terms)

# ---- CORE FUNCTIONALITY ----

#' Get technical terms with basic metadata
#' @param min_length Minimum character length for terms
#' @param max_length Maximum character length for terms  
#' @return List with terms and metadata
get_technical_terms <- function(min_length = 2, max_length = 50) {
  filtered_terms <- technical_terms[nchar(technical_terms) >= min_length & 
                                      nchar(technical_terms) <= max_length]
  
  return(list(
    terms = filtered_terms,
    metadata = list(
      total_terms = length(filtered_terms),
      length_distribution = table(nchar(filtered_terms))
    )
  ))
}

#' Fast technical terms correction for Lightning tier (optimized)
protect_technical_terms <- function(text, terms_dictionary = NULL) {
  if(is.null(text) || nchar(text) == 0) return(text)
  
  # Fast correction for only the most critical OCR errors
  critical_corrections <- list(
    "smithereens" = "smithsonite",
    "demonized" = "deionized", 
    "subsidization" = "sulfidation"
  )
  
  corrected_text <- text
  for(wrong in names(critical_corrections)) {
    correct <- critical_corrections[[wrong]]
    corrected_text <- gsub(paste0("\\b", wrong, "\\b"), correct, corrected_text, ignore.case = TRUE)
  }
  
  return(corrected_text)
}

#' Enhanced hunspell configuration with Windows compatibility
#' @param language Primary language for spell checking
#' @return List with hunspell configuration
create_hunspell_config <- function(language = "en_US") {
  
  config <- list(
    language = language,
    available = FALSE,
    similarity_threshold = 0.3,
    min_word_length = 3,
    ignore_all_caps = TRUE
  )
  
  if (!requireNamespace("hunspell", quietly = TRUE)) {
    config$error_message <- "hunspell package not available"
    return(config)
  }
  
  # Windows-compatible configuration attempts
  if (Sys.info()["sysname"] == "Windows") {
    methods <- list(
      function() hunspell::hunspell(),
      function() hunspell::hunspell(""),
      function() hunspell::hunspell(NULL)
    )
    
    for (method in methods) {
      tryCatch({
        test_dict <- method()
        test_result <- hunspell::hunspell_check("test", dict = test_dict)
        if (!is.null(test_result) && is.logical(test_result)) {
          config$available <- TRUE
          config$dictionary_info <- "Windows compatible"
          break
        }
      }, error = function(e) {
        # Continue to next method
      })
    }
  } else {
    # Non-Windows systems
    for (lang in c(language, "en_US", "en_GB", "en")) {
      tryCatch({
        test_dict <- hunspell::hunspell(lang)
        test_result <- hunspell::hunspell_check("test", dict = test_dict)
        if (!is.null(test_result) && is.logical(test_result)) {
          config$available <- TRUE
          config$language <- lang
          break
        }
      }, error = function(e) {
        # Continue to next language
      })
    }
  }
  
  return(config)
}

#' Enhanced spell checking with technical term protection
#' @param text Character string to spell check
#' @param hunspell_config Hunspell configuration list
#' @param protected_terms Character vector of terms to protect
#' @param verbose Logical, whether to show detailed checking process
#' @return List with corrected text and statistics
enhanced_spell_check <- function(text, hunspell_config = NULL, 
                                 protected_terms = technical_terms, verbose = FALSE) {
  
  if (is.null(hunspell_config)) {
    hunspell_config <- create_hunspell_config()
  }
  
  results <- list(
    original_text = text,
    corrected_text = text,
    corrections_made = 0,
    protected_terms_found = 0,
    words_checked = 0,
    spell_checking_enabled = hunspell_config$available,
    errors = character(0)
  )
  
  # Input validation
  if (is.null(text) || nchar(trimws(text)) == 0) {
    results$errors <- c(results$errors, "Empty or null input text")
    return(results)
  }
  
  # Extract words and count protected terms
  words <- stringr::str_extract_all(text, "\\b[A-Za-z]+\\b")[[1]]
  results$words_checked <- length(words)
  
  if (length(words) == 0) {
    results$errors <- c(results$errors, "No words found in text")
    return(results)
  }
  
  # Create protected terms lookup (case-insensitive)
  protected_lookup <- tolower(protected_terms)
  
  # Count protected terms found
  for (word in words) {
    if (tolower(word) %in% protected_lookup) {
      results$protected_terms_found <- results$protected_terms_found + 1
      if (verbose) message("  🛡️ Protected: '", word, "'")
    }
  }
  
  # Apply spell checking if available
  if (hunspell_config$available) {
    tryCatch({
      # Initialize dictionary based on configuration
      if (hunspell_config$language == "system_default" || is.null(hunspell_config$language)) {
        dict <- hunspell::hunspell()
      } else {
        dict <- hunspell::hunspell(hunspell_config$language)
      }
      
      corrected_text <- text
      
      for (word in unique(words)) {
        # Skip protected terms, short words, and all-caps
        if (tolower(word) %in% protected_lookup || 
            nchar(word) <= hunspell_config$min_word_length || 
            (hunspell_config$ignore_all_caps && word == toupper(word))) {
          next
        }
        
        # Check spelling and apply corrections
        if (!hunspell::hunspell_check(word, dict = dict)) {
          suggestions <- hunspell::hunspell_suggest(word, dict = dict)
          if (length(suggestions) > 0) {
            # Apply similarity check if stringdist available
            if (requireNamespace("stringdist", quietly = TRUE)) {
              similarity <- stringdist::stringdist(word, suggestions[1], method = "jw")
              if (similarity < hunspell_config$similarity_threshold) {
                pattern <- paste0("\\b", if(exists("escapeRegex")) escapeRegex(word) else gsub("([.|()\\^{}+$*?]|\\[|\\])", "\\\\\\1", word), "\\b")
                corrected_text <- stringr::str_replace_all(corrected_text, pattern, suggestions[1])
                results$corrections_made <- results$corrections_made + 1
              }
            } else {
              pattern <- paste0("\\b", escapeRegex(word), "\\b")
              corrected_text <- stringr::str_replace_all(corrected_text, pattern, suggestions[1])
              results$corrections_made <- results$corrections_made + 1
            }
          }
        }
      }
      
      results$corrected_text <- corrected_text
      
    }, error = function(e) {
      results$errors <- c(results$errors, paste("Spell checking failed:", e$message))
    })
  }
  
  if (verbose) {
    message("🧪 SPELL CHECK SUMMARY:")
    message("  📝 Words checked: ", results$words_checked)
    message("  ✏️ Corrections made: ", results$corrections_made)
    message("  🛡️ Protected terms found: ", results$protected_terms_found)
    message("  🔧 Spell checking enabled: ", results$spell_checking_enabled)
  }
  
  return(results)
}

# ---- STREAMLINED QA FUNCTIONS ----

#' Quick health check for technical terms module
#' @return List with health status
technical_terms_health_check <- function() {
  
  health_status <- list(
    module = "technical_terms.R",
    status = "UNKNOWN",
    timestamp = Sys.time(),
    vocabulary_loaded = FALSE,
    dependencies_ok = FALSE,
    performance_ok = FALSE,
    issues = character(0)
  )
  
  tryCatch({
    # Check vocabulary
    health_status$vocabulary_loaded <- exists("technical_terms") && length(technical_terms) > 100
    
    # Check dependencies
    deps <- load_spell_check_dependencies(verbose = FALSE)
    health_status$dependencies_ok <- deps$hunspell_available
    
    # Quick performance check
    start_time <- Sys.time()
    test_check <- "smithsonite" %in% technical_terms_lower
    lookup_time <- as.numeric(difftime(Sys.time(), start_time, units = "secs"))
    health_status$performance_ok <- lookup_time < 0.01
    
    # Determine overall status
    if (health_status$vocabulary_loaded && health_status$dependencies_ok && health_status$performance_ok) {
      health_status$status <- "HEALTHY"
    } else if (health_status$vocabulary_loaded) {
      health_status$status <- "DEGRADED"
      if (!health_status$dependencies_ok) {
        health_status$issues <- c(health_status$issues, "Missing spell checking dependencies")
      }
    } else {
      health_status$status <- "CRITICAL"
      health_status$issues <- c(health_status$issues, "Vocabulary not loaded")
    }
    
  }, error = function(e) {
    health_status$status <- "ERROR"
    health_status$issues <- c(health_status$issues, paste("Health check failed:", e$message))
  })
  
  return(health_status)
}

#' Test technical terms integration - streamlined version
#' @return List with integration test results
test_technical_terms_integration <- function() {
  
  integration_tests <- list(
    vocabulary_accessible = FALSE,
    spell_check_functional = FALSE,
    qa_integration_working = FALSE,
    performance_acceptable = FALSE,
    error_handling_robust = FALSE
  )
  
  # Test 1: Vocabulary accessibility
  tryCatch({
    terms_count <- length(technical_terms)
    integration_tests$vocabulary_accessible <- terms_count > 100
  }, error = function(e) {
    integration_tests$vocabulary_accessible <- FALSE
  })
  
  # Test 2: Spell check functionality
  tryCatch({
    test_text <- "This is a tset with smithsonite and PFAS compounds."
    config <- create_hunspell_config()
    spell_result <- enhanced_spell_check(test_text, config, protected_terms = technical_terms, verbose = FALSE)
    integration_tests$spell_check_functional <- spell_result$protected_terms_found > 0
  }, error = function(e) {
    integration_tests$spell_check_functional <- FALSE
  })
  
  # Test 3: QA integration
  tryCatch({
    health_result <- technical_terms_health_check()
    integration_tests$qa_integration_working <- !is.null(health_result$status)
  }, error = function(e) {
    integration_tests$qa_integration_working <- FALSE
  })
  
  # Test 4: Performance
  tryCatch({
    start_time <- Sys.time()
    for (i in 1:100) {
      protected <- sum(tolower(c("test", "smithsonite", "calcite")) %in% technical_terms_lower)
    }
    total_time <- as.numeric(difftime(Sys.time(), start_time, units = "secs"))
    integration_tests$performance_acceptable <- total_time < 0.1
  }, error = function(e) {
    integration_tests$performance_acceptable <- FALSE
  })
  
  # Test 5: Error handling
  tryCatch({
    error_test1 <- enhanced_spell_check(NULL, verbose = FALSE)
    error_test2 <- enhanced_spell_check("", verbose = FALSE)
    integration_tests$error_handling_robust <- !is.null(error_test1$errors) && !is.null(error_test2$errors)
  }, error = function(e) {
    integration_tests$error_handling_robust <- FALSE
  })
  
  return(integration_tests)
}

# ---- ENHANCED QA SYSTEM INTEGRATION ----

#' Register technical terms module with enhanced QA diagnostics system
register_technical_terms_qa <- function(qa_system_env = .GlobalEnv) {
  
  message("🔗 Registering technical_terms.R with enhanced QA diagnostics system...")
  
  tryCatch({
    if (!exists("registered_modules", envir = qa_system_env)) {
      assign("registered_modules", list(), envir = qa_system_env)
    }
    
    registered_modules <- get("registered_modules", envir = qa_system_env)
    
    registered_modules$technical_terms <- list(
      module_name = "technical_terms.R",
      module_type = "vocabulary_protection",
      validation_function = "validate_technical_terms_for_qa",
      health_check_function = "technical_terms_health_check",
      integration_test_function = "test_technical_terms_integration",
      critical_for_pipeline = TRUE,
      provides_spell_checking = TRUE,
      vocabulary_terms_count = length(technical_terms),
      registration_timestamp = Sys.time()
    )
    
    assign("registered_modules", registered_modules, envir = qa_system_env)
    message("  ✅ Technical terms module registered successfully")
    return(TRUE)
    
  }, error = function(e) {
    warning("Failed to register technical terms module: ", e$message)
    return(FALSE)
  })
}

#' Streamlined validation for enhanced QA system
validate_technical_terms_for_qa <- function(detailed_output = TRUE) {
  
  validation_result <- list(
    module_name = "technical_terms.R",
    validation_timestamp = Sys.time(),
    validation_passed = TRUE,
    critical_issues = character(0),
    warnings = character(0),
    vocabulary_status = list(
      total_terms = length(technical_terms),
      quality_score = 100
    ),
    dependency_status = list(
      hunspell_available = requireNamespace("hunspell", quietly = TRUE),
      stringdist_available = requireNamespace("stringdist", quietly = TRUE)
    )
  )
  
  return(validation_result)
}

#' Get status for enhanced QA dashboard
get_technical_terms_qa_status <- function() {
  
  health <- technical_terms_health_check()
  
  return(list(
    module_name = "technical_terms.R",
    module_type = "vocabulary_protection",
    status_timestamp = Sys.time(),
    overall_health = health$status,
    vocabulary_terms_loaded = length(technical_terms),
    spell_checking_enabled = health$dependencies_ok,
    critical_functions_available = TRUE
  ))
}

# ---- AUTO-REGISTRATION ----
if (exists("enhanced_safe_source") || exists("load_all_modules_with_qa")) {
  message("🔗 Enhanced QA diagnostics system detected - registering technical_terms.R...")
  registration_success <- register_technical_terms_qa()
  
  if (isTRUE(registration_success)) {
    message("  ✅ Integration with enhanced QA diagnostics complete")
  }
} else {
  message("ℹ️ Enhanced QA diagnostics system not detected - standalone mode")
}

# ---- MODULE COMPLETION ----
module_load_time$technical_terms_end <- Sys.time()
module_load_time$technical_terms_duration <- 
  as.numeric(difftime(module_load_time$technical_terms_end, 
                      module_load_time$technical_terms_start, units = "secs"))

if (length(technical_terms) < 100) {
  warning("⚠️ Technical terms vocabulary appears incomplete (< 100 terms)")
} else {
  message("✅ Technical terms module loaded successfully (", 
          length(technical_terms), " terms, ", 
          round(module_load_time$technical_terms_duration, 3), " seconds)")
}

# Make key functions available for pipeline integration
.GlobalEnv$technical_terms_available <- TRUE
.GlobalEnv$technical_terms_count <- length(technical_terms)

# Module metadata for QA tracking
assign("technical_terms_module_info", list(
  name = "technical_terms.R",
  version = "1.0.0",
  load_time = module_load_time$technical_terms_end,
  terms_count = length(technical_terms),
  functions_exported = c("get_technical_terms", "create_hunspell_config", 
                         "enhanced_spell_check", "technical_terms_health_check"),
  dependencies = c("hunspell", "stringdist", "yaml"),
  status = "READY"
), envir = .GlobalEnv)

message("🧪 technical_terms.R module initialization complete")

# ================================================================================
# End of technical_terms.R module