# File Name: config_validation.R
# Author: John Bartos | Date: 2025-09-06
# Role: Centralized configuration initialization/normalization/validation for the PDF pipeline with modern defaults (32-core
#       aware), legacy→current key mapping, library loading/verification, tier/threshold checks, summary printing, and YAML I/O.

# Public API
# - initialize_config(custom_config = NULL, config_file = NULL, verbose = TRUE): Orchestrates library checks, merges DEFAULTS+YAML+overrides, normalizes/validates, assigns CONFIG in .GlobalEnv, and returns it.
# - load_and_validate_libraries(required_libs = required_libraries, optional_libs = optional_libraries, verbose = TRUE): Ensures required packages are installed/attached and reports optional package availability.
# - normalize_config(cfg): Maps legacy keys to current names, sets implied values (e.g., output_dir←pdf_dir), and coerces types.
# - validate_config(cfg): Bounds workers by detected cores, validates memory/tiers/output_format/paths, and adjusts OCR core use.
# - warn_unknown_keys(overrides, known_keys = names(DEFAULTS)): Emits an info message for override keys not recognized by this module.
# - print_modern_config_summary(cfg): Prints a concise, human-readable summary of key configuration parameters.
# - export_config_to_yaml(config, file_path): Writes a configuration list to YAML and returns TRUE/FALSE.
# - import_config_from_yaml(file_path): Reads a YAML file into a configuration list or returns NULL on error.

# Strategy & Control
# - initialize_config(): Master entrypoint coordinating load→merge→normalize→validate→summarize→publish(CONFIG).
# - validate_config(): Decision engine for worker counts, memory guidance, OCR cores, format defaults, and path gating.

# Validation
# - validate_config(): Enforces CPU/memory/threshold/format/path constraints with stops/warnings and auto-clamping.
# - validate_token_bounds(min_tokens, target_tokens, max_tokens, min_tail_tokens): Checks token bound consistency and returns ok/errors.

# Exporters
# - export_config_to_yaml(): Serializes cfg to disk as YAML with simple success/failure signaling.
# - import_config_from_yaml(): Deserializes YAML into a cfg list with message-level error handling.

# Helpers
# - `%||%`: Null-coalescing operator used for safe defaults.
# - required_libraries / optional_libraries: Package name vectors consumed by load_and_validate_libraries().
# - parallel::detectCores (external): Hardware probe used for worker sizing.
# - yaml::read_yaml / yaml::write_yaml (external): YAML I/O primitives invoked by import/export.

# Config Keys (consumed)
# - pdf_dir: Source directory; validated for existence when provided; also used to default output_dir.
# - output_dir: Destination directory; defaults to pdf_dir when unset.
# - output_format ("jsonl" default): Must be one of {"jsonl","json","csv","text"}; invalid values coerced to "jsonl".
# - memory_limit_mb (8000): Must be ≥1024; warns if below recommendations for parallel_max_workers.
# - max_memory_per_worker (1500): Used to compute recommended total memory.
# - parallel_processing (TRUE): Present but not decision-making here.
# - batch_processing (TRUE): Present but not decision-making here.
# - parallel_max_workers (auto): Clamped to [1, detectCores()]; auto-computed based on core tiers (≥32/≥16/≥8/else).
# - max_cores (legacy alias): Mapped to parallel_max_workers when present.
# - ocr_parallel (FALSE): Governs OCR core clamping strategy.
# - ocr_max_cores (4): Capped by detectCores() when ocr_parallel=TRUE else ≤8.
# - three_tier_ocr_enabled (TRUE): Gates tier summary printing.
# - default_ocr_tier ("lightning"): Displayed in summary.
# - lightning_threshold_wpp (22), standard_threshold_wpp (15), intensive_threshold_wpp (10): Required non-negative ints; relative order warned.
# - target_tokens (750): Display only.
# - max_chunk_words (900), logical_chunking (TRUE), semantic_chunking (FALSE), enhanced_metadata (TRUE): Read/printed where applicable.
# - use_ocr_fallback, ocr_threshold_words (10), ocr_density (300), ocr_language ("eng"), enable_spell_check, ocr_quality_assessment,
#   ocr_fallback_enabled: Present; some values printed, none alter validation logic here.
# - pdf_repair_enabled (TRUE), pdf_repair_character_threshold (100), pdf_repair_max_attempts (4), pdf_repair_ocr_dpi (200),
#   pdf_repair_memory_cleanup (TRUE): Printed or coerced; no hard gating beyond type normalization.
# - fast_mode (TRUE), skip_simple_pdfs (TRUE), intelligent_ocr_detection (TRUE), speed_priority_mode (FALSE): Normalized/printed only.

# Types
# - Config*: { pdf_dir?, output_dir?, output_format*, memory_limit_mb*, max_memory_per_worker*, parallel_processing*, batch_processing*,
#              parallel_max_workers*, max_cores?, ocr_parallel*, ocr_max_cores*, three_tier_ocr_enabled*, default_ocr_tier*,
#              lightning_threshold_wpp*, standard_threshold_wpp*, intensive_threshold_wpp*, target_tokens*, max_chunk_words*,
#              logical_chunking*, semantic_chunking*, enhanced_metadata*, use_ocr_fallback*, ocr_threshold_words*, ocr_density*,
#              ocr_language*, enable_spell_check*, ocr_quality_assessment*, ocr_fallback_enabled*, pdf_repair_enabled*,
#              pdf_repair_character_threshold*, pdf_repair_max_attempts*, pdf_repair_ocr_dpi*, pdf_repair_memory_cleanup*,
#              fast_mode*, skip_simple_pdfs*, intelligent_ocr_detection*, speed_priority_mode* }.
# - LibraryLoadResult*: { required_loaded*:bool, optional_loaded*:bool, missing_required*:[string], missing_optional*:[string] }.
# - TokenBoundsValidationResult*: { ok*:bool, errors*:[string] }.
# - ExportResult: TRUE|FALSE; ImportResult: Config|NULL.

# Invariants / Contracts
# - parallel_max_workers ∈ [1, detectCores()] after validation; auto-computed when unset.
# - output_format ∈ {"jsonl","json","csv","text"} post-validation.
# - pdf_dir must exist if provided; otherwise validation stops.
# - Legacy keys are mapped before validation; integer/logical keys are coerced deterministically.
# ================================================================================

# Helper: null-coalescing operator (kept tiny & local)
`%||%` <- function(a, b) if (!is.null(a)) a else b

if (isTRUE(getOption("pipeline_reset_config_on_source", FALSE))) {
  if (exists("CONFIG", envir = .GlobalEnv)) rm(CONFIG, envir = .GlobalEnv)
}

# ---- REQUIRED & OPTIONAL LIBRARIES ----
required_libraries <- c(
  "text2vec", "data.table", "stringr", "lsa", "irlba", "jsonlite",
  "pdftools", "magick", "tesseract", "hunspell", "stringdist",
  "yaml", "dplyr"
)
optional_libraries <- c("parallel", "foreach", "doParallel", "roxygen2", "testthat")

load_and_validate_libraries <- function(required_libs = required_libraries,
                                        optional_libs = optional_libraries,
                                        verbose = TRUE) {
  if (verbose) message("🔍 QA DIAGNOSTIC: Loading and validating libraries...")
  
  missing_required <- required_libs[!suppressWarnings(sapply(required_libs, function(x)
    require(x, character.only = TRUE, quietly = TRUE)))]
  
  missing_optional <- optional_libs[!suppressWarnings(sapply(optional_libs, function(x)
    require(x, character.only = TRUE, quietly = TRUE)))]
  
  if (length(missing_required) > 0) {
    stop("❌ QA FAIL: Missing required libraries: ",
         paste(missing_required, collapse = ", "),
         "\n💡 Install with: install.packages(c('",
         paste(missing_required, collapse = "', '"), "'))")
  } else if (verbose) {
    message("✅ QA PASS: All required libraries loaded successfully")
  }
  
  # Attach required
  for (lib in required_libs) suppressWarnings(library(lib, character.only = TRUE, quietly = !verbose))
  # Attach optional if installed
  for (lib in optional_libs) if (lib %in% rownames(installed.packages()))
    suppressWarnings(library(lib, character.only = TRUE, quietly = !verbose))
  
  list(
    required_loaded = TRUE,
    optional_loaded = length(missing_optional) == 0,
    missing_required = missing_required,
    missing_optional = missing_optional
  )
}

# =============================================================================
# 1) MODERN DEFAULTS WITH 32-CORE SUPPORT
# =============================================================================
DEFAULTS <- list(
  # IO
  pdf_dir = NULL,
  output_dir = NULL,
  output_format = "jsonl",
  
  # Memory
  memory_limit_mb = 8000L,
  max_memory_per_worker = 1500L,
  memory_cleanup_frequency = 10L,
  
  # Parallel (no 8-core cap)
  parallel_processing = TRUE,
  batch_processing = TRUE,
  parallel_max_workers = max(1L, min(24L, parallel::detectCores() - 1L)),
  max_cores = NULL,     # legacy alias
  ocr_max_cores = 4L,
  ocr_parallel = FALSE,
  
  # Three-tier OCR
  three_tier_ocr_enabled = TRUE,
  default_ocr_tier = "lightning",
  intelligent_tier_selection = TRUE,
  tier_auto_fallback = TRUE,
  speed_priority_mode = FALSE,
  
  # Column Detection (enhanced with quality controls)
  column_detection_enabled = TRUE,
  column_processing_dpi = 400L,  
  column_detection_threshold = 80L,
  force_column_detection = FALSE,
  columnization_mode = "text_first",  
  columnization_min_word_ratio = 0.90,  
  columnization_accept_on_char_ratio = 0.90,
  
  # OCR thresholds (words/page, new names)
  lightning_threshold_wpp = 22L,   # Moderate Lightning bias
  standard_threshold_wpp  = 15L,   # Standard for low-medium density
  intensive_threshold_wpp = 10L,   # Intensive for problem documents
  
  # Token & chunking
  target_tokens = 750L,
  overlap_percent = 12.5,
  max_chunk_words = 900L,
  logical_chunking = TRUE,
  semantic_chunking = FALSE,
  enhanced_metadata = TRUE,
  
  # OCR quality & mechanics
  use_ocr_fallback = TRUE,
  ocr_threshold_words = 10L,
  ocr_density = 300L,
  ocr_language = "eng",
  enable_spell_check = FALSE,
  ocr_quality_assessment = TRUE,
  ocr_fallback_enabled = TRUE,
  
  # PDF Repair
  pdf_repair_enabled = TRUE,
  pdf_repair_character_threshold = 100L,
  pdf_repair_max_attempts = 4L,
  pdf_repair_ocr_dpi = 200L,
  pdf_repair_memory_cleanup = TRUE,
  
  # Perf flags
  fast_mode = TRUE,
  skip_simple_pdfs = TRUE,
  intelligent_ocr_detection = TRUE
)

# Token bounds sanity check - prevents the logical contradiction
validate_token_bounds <- function(min_tokens, target_tokens, max_tokens, min_tail_tokens) {
  errs <- c()
  if (min_tail_tokens > min_tokens) {
    errs <- c(errs, sprintf("min_tail_tokens (%d) must be ≤ min_tokens (%d)", 
                            min_tail_tokens, min_tokens))
  }
  if (min_tokens > target_tokens) {
    errs <- c(errs, sprintf("min_tokens (%d) must be ≤ target_tokens (%d)", 
                            min_tokens, target_tokens))
  }
  if (target_tokens > max_tokens) {
    errs <- c(errs, sprintf("target_tokens (%d) must be ≤ max_tokens (%d)", 
                            target_tokens, max_tokens))
  }
  list(ok = length(errs) == 0, errors = errs)
}

# Set corrected defaults
if (!exists("min_tokens"))        min_tokens <- 200L
if (!exists("target_tokens"))     target_tokens <- 750L  
if (!exists("max_tokens"))        max_tokens <- 1200L
if (!exists("min_tail_tokens"))   min_tail_tokens <- 150L  

# Validate configuration
.tbv <- validate_token_bounds(min_tokens, target_tokens, max_tokens, min_tail_tokens)
if (!.tbv$ok) {
  stop("❌ Token bounds config invalid: ", paste(.tbv$errors, collapse="; "))
}

# =============================================================================
# 2) NORMALIZATION (Backward Compatibility)
# =============================================================================
normalize_config <- function(cfg) {
  message("🔧 Normalizing configuration parameters...")
  
  # Legacy → current mapping
  if (!is.null(cfg$max_cores) && is.null(cfg$parallel_max_workers)) {
    cfg$parallel_max_workers <- cfg$max_cores
    message("  📝 Mapped max_cores → parallel_max_workers")
  }
  
  legacy_mappings <- list(
    lightning_tier_word_threshold = "lightning_threshold_wpp",
    standard_tier_word_threshold  = "standard_threshold_wpp",
    intensive_tier_word_threshold = "intensive_threshold_wpp",
    intensive_fallback_threshold  = "intensive_threshold_wpp"
  )
  for (old_name in names(legacy_mappings)) {
    new_name <- legacy_mappings[[old_name]]
    if (!is.null(cfg[[old_name]]) && is.null(cfg[[new_name]])) {
      cfg[[new_name]] <- cfg[[old_name]]
      message("  📝 Mapped ", old_name, " → ", new_name)
    }
  }
  
  # Default output_dir to pdf_dir if unset
  if (is.null(cfg$output_dir) && !is.null(cfg$pdf_dir)) {
    cfg$output_dir <- cfg$pdf_dir
  }
  
  # Coercions
  integer_keys <- c(
    "memory_limit_mb","max_memory_per_worker","parallel_max_workers","ocr_max_cores",
    "memory_cleanup_frequency","target_tokens",
    "lightning_threshold_wpp","standard_threshold_wpp","intensive_threshold_wpp",
    "max_chunk_words","ocr_threshold_words","ocr_density",
    "pdf_repair_character_threshold","pdf_repair_max_attempts","pdf_repair_ocr_dpi",
    "column_processing_dpi","column_detection_threshold"  # ADD THESE
  )
  for (k in integer_keys) if (!is.null(cfg[[k]])) cfg[[k]] <- suppressWarnings(as.integer(cfg[[k]]))
  
  logical_keys <- c(
    "parallel_processing","batch_processing","ocr_parallel",
    "three_tier_ocr_enabled","intelligent_tier_selection","tier_auto_fallback",
    "logical_chunking","semantic_chunking","enhanced_metadata","use_ocr_fallback",
    "enable_spell_check","ocr_quality_assessment","ocr_fallback_enabled",
    "pdf_repair_enabled","fast_mode","skip_simple_pdfs","intelligent_ocr_detection",
    "speed_priority_mode","pdf_repair_memory_cleanup",
    "column_detection_enabled","force_column_detection"  # ADD THESE
  )
  for (k in logical_keys) if (!is.null(cfg[[k]])) cfg[[k]] <- as.logical(cfg[[k]])
  
  message("✅ Configuration normalization complete")
  cfg
}

# =============================================================================
# 3) ENHANCED VALIDATION WITH 32-CORE SUPPORT
# =============================================================================
validate_config <- function(cfg) {
  message("🔍 Validating configuration for high-performance operation...")
  
  sys_cores <- parallel::detectCores()
  if (is.na(sys_cores) || sys_cores < 1L) {
    sys_cores <- 1L
    warning("Could not detect CPU cores, assuming 1 core")
  }
  message("  🖥️ Detected ", sys_cores, " CPU cores")
  
  # Smart workers
  if (is.null(cfg$parallel_max_workers) || is.na(cfg$parallel_max_workers)) {
    if (sys_cores >= 32)      default_workers <- 24L
    else if (sys_cores >= 16) default_workers <- floor(sys_cores * 0.75)
    else if (sys_cores >= 8)  default_workers <- sys_cores - 1L
    else                      default_workers <- max(1L, sys_cores - 1L)
    cfg$parallel_max_workers <- default_workers
    message("  🎯 Auto-calculated workers: ", default_workers)
  }
  cfg$parallel_max_workers <- max(1L, min(cfg$parallel_max_workers, sys_cores))
  
  if (sys_cores >= 16 && cfg$parallel_max_workers > 8) {
    message("  🚀 HIGH-PERFORMANCE MODE: ", cfg$parallel_max_workers, " workers on ", sys_cores, " cores")
    if (cfg$memory_limit_mb < 16000L) {
      message("  ⚠️ Recommended: Increase memory_limit_mb to 16000+ for ",
              cfg$parallel_max_workers, " workers")
    }
    if (cfg$ocr_parallel) {
      message("  ⚠️ Recommended: Set ocr_parallel=FALSE for stability with high core counts")
    }
  }
  
  # OCR cores
  if (is.null(cfg$ocr_max_cores) || is.na(cfg$ocr_max_cores)) {
    cfg$ocr_max_cores <- if (sys_cores >= 16) 4L else min(4L, max(1L, sys_cores - 1L))
  }
  if (isTRUE(cfg$ocr_parallel)) {
    cfg$ocr_max_cores <- max(1L, min(cfg$ocr_max_cores, sys_cores))
  } else {
    cfg$ocr_max_cores <- min(cfg$ocr_max_cores, 8L)
  }
  
  # Memory sanity
  if (is.null(cfg$memory_limit_mb) || cfg$memory_limit_mb < 1024L) {
    warning("memory_limit_mb too low; raising to 2048 MB for stability")
    cfg$memory_limit_mb <- 2048L
  }
  
  recommended_memory <- cfg$parallel_max_workers * (cfg$max_memory_per_worker %||% 1500L)
  if (cfg$memory_limit_mb < recommended_memory) {
    message("  💡 Optimal memory for ", cfg$parallel_max_workers, " workers: ",
            ceiling(recommended_memory / 1000), "GB")
  }
  if (!is.null(cfg$max_memory_per_worker) && cfg$max_memory_per_worker < 256L) {
    warning("max_memory_per_worker too low; raising to 512 MB")
    cfg$max_memory_per_worker <- 512L
  }
  
  # Tier thresholds
  req <- c("lightning_threshold_wpp","standard_threshold_wpp","intensive_threshold_wpp")
  for (t in req) if (is.null(cfg[[t]]) || cfg[[t]] < 0L) stop("Invalid or missing threshold: ", t)
  if (cfg$lightning_threshold_wpp >= cfg$standard_threshold_wpp) {
    warning("lightning_threshold_wpp should be < standard_threshold_wpp for optimal tier selection")
  }
  
  # Output format
  valid_formats <- c("jsonl","json","csv","text")
  if (!cfg$output_format %in% valid_formats) {
    warning("Unknown output_format '", cfg$output_format, "'; defaulting to 'jsonl'")
    cfg$output_format <- "jsonl"
  }
  
  # Directory existence (if provided now)
  if (!is.null(cfg$pdf_dir) && !dir.exists(cfg$pdf_dir)) {
    stop("PDF directory does not exist: ", cfg$pdf_dir)
  }
  
  message("✅ Configuration validation complete")
  cfg
}

# =============================================================================
# 4) UNKNOWN KEY WARNING
# =============================================================================
warn_unknown_keys <- function(overrides, known_keys = names(DEFAULTS)) {
  extra_known <- c(
    "output_file","json_include_metadata","words_per_file","overlap_words",
    "min_paragraph_length","create_zip","preserve_structure","include_embeddings",
    "section_min_words","section_max_words","semantic_threshold","llm_optimized_format",
    "force_tier","quality_score_lightning_min","ocr_force_approach",
    "ocr_quality_threshold_high","ocr_quality_threshold_medium","ocr_config_preset",
    "batch_tier_optimization","auto_tier_adjustment","speed_priority_mode",
    "min_chunk_words","column_detection_enabled","column_processing_dpi",
    "column_detection_threshold","force_column_detection"  # ADD THESE
  )
  known_keys <- union(known_keys, extra_known)
  
  unknown <- setdiff(names(overrides), known_keys)
  if (length(unknown)) {
    message("ℹ️ Ignoring unknown config keys: ", paste(unknown, collapse = ", "))
    message("💡 Known keys: ", paste(head(known_keys, 10), collapse = ", "),
            if (length(known_keys) > 10) "..." else "")
  }
}

# =============================================================================
# 5) INITIALIZATION ENTRYPOINT
# =============================================================================
initialize_config <- function(custom_config = NULL, config_file = NULL, verbose = TRUE) {
  if (verbose) message("🚀 Initializing modern PDF processing configuration...")
  
  # Libraries
  lib_ok <- load_and_validate_libraries(verbose = verbose)
  if (!lib_ok$required_loaded) stop("❌ Cannot proceed without required libraries")
  
  # Start defaults
  cfg <- DEFAULTS
  
  # From YAML (optional)
  if (!is.null(config_file) && file.exists(config_file)) {
    tryCatch({
      file_config <- yaml::read_yaml(config_file)
      cfg <- modifyList(cfg, file_config)
      message("📁 Loaded configuration from: ", config_file)
    }, error = function(e) warning("Failed to load config file: ", e$message))
  }
  
  # Apply overrides
  if (!is.null(custom_config) && length(custom_config) > 0) {
    warn_unknown_keys(custom_config)
    cfg <- modifyList(cfg, custom_config)
    if (verbose) message("🔧 Applied ", length(custom_config), " custom overrides")
  }
  
  # Normalize & validate
  cfg <- normalize_config(cfg)
  cfg <- validate_config(cfg)
  
  if (verbose) print_modern_config_summary(cfg)
  
  assign("CONFIG", cfg, envir = .GlobalEnv)
  cfg
}

# =============================================================================
# 6) SUMMARY
# =============================================================================
print_modern_config_summary <- function(cfg) {
  cat("\n🎯 MODERN CONFIGURATION SUMMARY\n")
  cat("===============================\n")
  cat("📁 PDF Directory: ", cfg$pdf_dir %||% "<unset>", "\n")
  cat("📤 Output Format: ", cfg$output_format, "\n")
  cat("💾 Memory Limit: ", cfg$memory_limit_mb, " MB\n")
  cat("🧵 Parallel Workers: ", cfg$parallel_max_workers, "\n")
  cat("🧠 OCR Processing: ",
      if (cfg$ocr_parallel) paste0("PARALLEL (", cfg$ocr_max_cores, " cores)") else "SEQUENTIAL", "\n")
  
  if (cfg$three_tier_ocr_enabled) {
    cat("⚡ Three-Tier OCR: ENABLED\n")
    cat("  🎯 Default Tier: ", cfg$default_ocr_tier, "\n")
    cat("  📊 Thresholds (wpp): L=", cfg$lightning_threshold_wpp,
        " / S=", cfg$standard_threshold_wpp, " / I=", cfg$intensive_threshold_wpp, "\n")
  }
  cat("📰 Column Detection: ", if (cfg$column_detection_enabled) "ENABLED" else "DISABLED", "\n")
  if (cfg$pdf_repair_enabled) cat("🔧 PDF Repair: ENABLED\n")
  
  cat("🎯 Token Target: ", cfg$target_tokens, "\n")
  cat("🧠 Logical Chunking: ", cfg$logical_chunking, "\n")
  cat("===============================\n\n")
}


# =============================================================================
# 7) EXPORT / IMPORT
# =============================================================================
export_config_to_yaml <- function(config, file_path) {
  tryCatch({
    yaml::write_yaml(config, file_path)
    message("✅ Configuration exported to: ", file_path)
    TRUE
  }, error = function(e) {
    message("❌ Failed to export configuration: ", e$message)
    FALSE
  })
}

import_config_from_yaml <- function(file_path) {
  tryCatch({
    config <- yaml::read_yaml(file_path)
    message("✅ Configuration imported from: ", file_path)
    config
  }, error = function(e) {
    message("❌ Failed to import configuration: ", e$message)
    NULL
  })
}

message("✅ config_validation.R loaded successfully")
message("🚀 32-core support enabled with intelligent scaling")
message("🔧 Use initialize_config(custom_config = your_overrides) to configure")
message("📋 Legacy parameter names automatically mapped for compatibility")

# ================================================================================
# End of config_validation.R module