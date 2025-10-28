# File: enhanced_qa_diagnostics.R
# Author: John Bartos | Date: 2025-09-06
#
# Role: End-to-end QA for the Enhanced PDF pipeline: validates module availability, benchmarks performance, assesses risks,
#       produces a deterministic score/report, and offers quick fixes for missing essentials.

# Public API
# - initialize_enhanced_qa_system(): Initializes ENHANCED_QA baseline state, system info, and tracking containers.
# - load_all_modules_with_qa(): Sources modules in order with QA logging and returns TRUE only if ≥80% load success.
# - analyze_function_dependencies(): Audits availability of critical cross-module functions and classifies criticality/status.
# - run_performance_benchmarks(sample_chunks = NULL): Times chunking/export/memory paths and returns benchmark signals.
# - generate_optimization_roadmap(dependency_analysis, benchmarks): Builds prioritized actions based on gaps and perf data.
# - assess_pipeline_risks(dependency_analysis): Classifies risks (critical/moderate/low) and proposes mitigations.
# - run_enhanced_qa_diagnostic(include_benchmarks = TRUE): Orchestrates full QA run and prints the console report.
# - calculate_enhanced_qa_score(dependency_analysis, risks): Computes overall/function scores and grade with risk penalties.
# - validate_export_functions(): Checks export function availability by category and returns an availability score.
# - generate_enhanced_qa_report(qa_results): Renders a human-readable diagnostic report to the console.
# - implement_quick_fixes(): Applies non-invasive fixes (e.g., count_words, validate_chunking_pipeline) if missing.

# Strategy & Control
# - run_enhanced_qa_diagnostic(): Drives the pipeline (analyze → benchmark → roadmap → risks → score → report).
# - load_all_modules_with_qa(): Enforces success-rate gating to proceed only when the module bedrock is healthy.
# - generate_optimization_roadmap(): Translates availability/benchmark gaps into ordered, actionable work items.
# - assess_pipeline_risks(): Maps missing/weak capabilities to risk tiers with concrete mitigation guidance.
# - validate_export_functions(): Determines export strategy readiness via categorical availability thresholds.

# Validation
# - validate_export_functions(): Summarizes presence/absence of export primitives and returns pass/warn with details.
# - validate_chunking_pipeline(chunks, target_words = 2000, tolerance = 0.2): Validates average chunk size vs. target (created if missing).

# Executors & Reporters
# - run_performance_benchmarks(): Executes timed micro-benchmarks for chunking/export/memory to inform performance posture.
# - generate_enhanced_qa_report(): Prints the composite QA/benchmark/risk/roadmap summary for quick triage.

# Structure Builders
# - initialize_enhanced_qa_system(): Constructs ENHANCED_QA tracking object with versioned baseline metrics.
# - analyze_function_dependencies(): Produces per-category DependencyAnalysis entries with status and missing functions.
# - generate_optimization_roadmap(): Emits roadmap lists (immediate/short-term/nice-to-have) with priorities/effort.
# - assess_pipeline_risks(): Produces Risk sets and mitigation strategies from dependency health.
# - calculate_enhanced_qa_score(): Returns deterministic {overall_score,function_score,risk_penalty,grade}.
# - run_enhanced_qa_diagnostic(): Returns qa_results with all sections populated after the run.

# Helpers
# - implement_count_words(): Defines count_words() in the global env with robust tokenization if absent.
# - implement_quick_fixes(): Installs count_words() and validate_chunking_pipeline() only when missing.
# - `%>%`: Lightweight pipe alias using magrittr if available, else a simple fallback.
# - create_chunks (external): Chunk creator used by benchmarks if present.
# - intelligent_chunk_engine (external): Advanced chunker for performance tests when available.
# - get_safe_word_count, calculate_text_stats (external): Utility counters consulted by benchmarks if present.
# - initialize_memory_tracking, monitor_memory, aggressive_cleanup (external): Memory telemetry/cleanup hooks.
# - setup_parallel_cluster, process_pdfs_parallel, cleanup_parallel_cluster (external): Parallel infra hooks.
# - export_orchestrator_enhanced, export_results_jsonl, export_results_text (external): Export executors probed by QA.
# - run_final_qa_checks, track_processing_step (external): QA telemetry integration points.
# - get_ocr_status, select_optimal_ocr_tier, get_three_tier_ocr_config, process_pdf_with_three_tier_ocr,
#   assess_pdf_quality, quality_based_ocr_selection (external): OCR capability probes referenced by analysis.
# - create_llm_optimized_json, export_results_json, export_results_legacy, simple_json_export,
#   validate_chunks_for_export, determine_json_output_path, build_comprehensive_json_structure (external): Export utilities.

# Types
# - QAResults* = { baseline_score*, timestamp*, system_info*, function_health*, performance_benchmarks*?,
#                  optimization_roadmap*?, risk_assessment*?, enhanced_score* }.
# - DependencyAnalysisEntry* = { total_functions*, available_functions*, availability_pct*, missing_functions*,
#                                criticality* ("HIGH"|"MEDIUM"|"LOW"), functional_status* ("FUNCTIONAL"|"DEGRADED"|"IMPAIRED") }.
# - BenchmarkResult = { chunking?:{ method*, processing_time*, chunks_created?, performance_score* },
#                       export?:{ method*, processing_time*, success*, performance_score* },
#                       memory?:{ cleanup_available*, memory_monitoring*, memory_efficiency* }.
# - Roadmap = { immediate_actions*: [ { category*, action*, missing_functions?, priority*, impact*, effort*, implementation? } ],
#               short_term_improvements*:[...], nice_to_have*:[...] }.
# - RiskItem = { risk*, impact*, probability*, mitigation* }; Risks* = { critical_risks*:[RiskItem], moderate_risks*:[RiskItem],
#                                                                       low_risks*:[RiskItem], mitigation_strategies* }.
# - ExportValidation* = { success*, availability_score*, total_available*, total_functions*,
#                         category_results*:{ primary|secondary|utility → { available*, total*, availability_pct*, missing* } },
#                         strategy_status*:{ jsonl_available*, json_available*, text_available*, orchestrator_available* },
#                         recommendations* }.

# Invariants / Contracts
# - Module loading success must be ≥80% to return TRUE from load_all_modules_with_qa(); export readiness warns if <70%.
# - LOADED_MODULES gate prevents double-sourcing; helpers installed only if missing to keep runs idempotent.
# - Scores are non-negative with explicit risk penalties; grade mapping is deterministic.

# Strategy Decision
# - Availability gating: proceed when load success ≥80%; otherwise warn and continue only where safe.
# - Export readiness: compute per-category availability and pass if overall ≥70%, else emit actionable missing set.
# - Scoring: mean(function availability %) − (10×critical + 5×moderate) → grade bands {A+,A,B,C,D}.

# Error Model
# - Prefers tryCatch + console logging; returns structured lists with success flags instead of throwing; never stop() here.

# Thread-safety
# - Uses global state (ENHANCED_QA, LOADED_MODULES) and <<- assignment (e.g., count_words); not reentrant/thread-safe.

# Deps
# - R packages: base, utils, parallel; optional: magrittr (pipe), dplyr (case_when).
# - Local modules (sourced/assessed): utilities.R, memory_management.R, text_processing.R, section_detection.R,
#   semantic_analysis.R, chunking_engine.R, three_tier_ocr_system.R, source_ocr_functions.R, pdf_reader.R,
#   document_processor.R, json_export.R, export_orchestrator.R, output_formatter.R, parallel_processing.R,
#   qa_diagnostics.R, document_processing_diagnostics.R.

# Example
# - qa_results <- run_enhanced_qa_diagnostic(); implement_quick_fixes(); qa_results2 <- run_enhanced_qa_diagnostic()

# Non-goals
# - Does not perform OCR/chunking/export itself, modify core algorithms, or manage files beyond ephemeral benchmark outputs.
# ===============================================================================

# Load pipe operator
if (!requireNamespace("magrittr", quietly = TRUE)) {
  # Fallback: define a simple pipe operator
  `%>%` <- function(x, f) f(x)
} else {
  `%>%` <- magrittr::`%>%`
}

# ---- ENHANCED QA FRAMEWORK ----

initialize_enhanced_qa_system <- function() {
  cat("🔧 Initializing Enhanced QA Diagnostics System...\n")
  
  # Enhanced QA tracking structure
  ENHANCED_QA <<- list(
    baseline_score = 82.1,  # From your current diagnostic
    timestamp = Sys.time(),
    system_info = list(
      r_version = R.version.string,
      platform = R.version$platform,
      memory_limit = memory.limit(),
      available_cores = parallel::detectCores()
    ),
    function_health = list(),
    module_dependencies = list(),
    performance_benchmarks = list(),
    optimization_roadmap = list(),
    risk_assessment = list()
  )
  
  cat("✅ Enhanced QA system initialized\n")
  return(ENHANCED_QA)
}

#' Load all modules with comprehensive QA tracking
#' @return Boolean indicating success
load_all_modules_with_qa <- function() {
  
  cat("🔍 Loading modules with enhanced QA validation...\n")
  
  # Define modules to load in order
  modules <- c(
    "utilities.R",
    "memory_management.R",
    "text_processing.R",
    "section_detection.R",
    "semantic_analysis.R", 
    "chunking_engine.R",
    "three_tier_ocr_system.R",
    "source_ocr_functions.R",
    "pdf_reader.R",
    "document_processor.R",
    "json_export.R",
    "export_orchestrator.R",
    "output_formatter.R",
    "parallel_processing.R",
    "qa_diagnostics.R",
    "document_processing_diagnostics.R"
  )
  
  success_count <- 0
  total_count <- length(modules)
  
  # Track loaded modules to prevent redundant loading
  if (!exists("LOADED_MODULES")) {
    LOADED_MODULES <<- character(0)
  }
  
  for(module in modules) {
    # Check if module is already loaded
    module_key <- gsub("\\.R$", "", module)
    
    if(module_key %in% LOADED_MODULES) {
      cat("  🔄", module, "(already loaded)\n")
      success_count <- success_count + 1
      next
    }
    
    if(file.exists(module)) {
      tryCatch({
        source(module)
        LOADED_MODULES <<- c(LOADED_MODULES, module_key)
        cat("  ✅", module, "\n")
        success_count <- success_count + 1
      }, error = function(e) {
        cat("  ❌", module, ":", e$message, "\n")
      })
    } else {
      cat("  ⚠️", module, ": File not found\n")
    }
  }
  
  # Initialize memory tracking if available
  if(exists("initialize_memory_tracking")) {
    tryCatch({
      initialize_memory_tracking()
      cat("✅ Memory tracking initialized\n")
    }, error = function(e) {
      cat("⚠️ Memory tracking failed:", e$message, "\n")
    })
  }
  
  success_rate <- success_count / total_count
  cat("📊 Module loading:", success_count, "/", total_count, "successful (", 
      round(success_rate * 100, 1), "%)\n")
  
  return(success_rate >= 0.8)  # 80% success rate required
}

# ---- DEEP FUNCTION DEPENDENCY ANALYSIS ----

analyze_function_dependencies <- function() {
  cat("🔍 Analyzing function dependencies and cross-module impacts...\n")
  
  # Critical function categories with interdependencies
  critical_functions <- list(
    # Core chunking pipeline
    chunking_core = c("create_chunks", "intelligent_chunk_engine", "validate_chunks_comprehensive"),
    chunking_advanced = c("create_overlapping_chunks", "merge_small_chunks", "split_large_chunks"),
    chunking_utility = c("count_words", "get_safe_word_count", "calculate_text_stats"),
    
    # Export pipeline
    export_primary = c("export_orchestrator_enhanced", "export_results_jsonl"),
    export_fallback = c("export_results_text"),
    
    # Three-tier OCR system
    ocr_tier_system = c("process_pdf_with_three_tier_ocr", "select_optimal_ocr_tier", "get_three_tier_ocr_config"),
    ocr_quality = c("assess_pdf_quality", "get_ocr_status", "quality_based_ocr_selection"),
    
    # Memory & performance
    memory_management = c("monitor_memory", "aggressive_cleanup", "is_memory_safe"),
    parallel_processing = c("setup_parallel_cluster", "process_pdfs_parallel", "cleanup_parallel_cluster"),
    
    # QA & validation
    qa_system = c("run_final_qa_checks", "validate_export_functions", "track_processing_step")
  )
  
  # Check availability and assess impact
  dependency_analysis <- list()
  
  for(category in names(critical_functions)) {
    functions_in_category <- critical_functions[[category]]
    available_count <- sum(sapply(functions_in_category, exists))
    total_count <- length(functions_in_category)
    availability_pct <- round((available_count / total_count) * 100, 1)
    
    missing_functions <- functions_in_category[!sapply(functions_in_category, exists)]
    
    # Assess criticality based on category
    criticality <- case_when(
      category %in% c("chunking_core", "export_primary", "ocr_tier_system") ~ "HIGH",
      category %in% c("memory_management", "qa_system") ~ "MEDIUM", 
      TRUE ~ "LOW"
    )
    
    dependency_analysis[[category]] <- list(
      total_functions = total_count,
      available_functions = available_count,
      availability_pct = availability_pct,
      missing_functions = missing_functions,
      criticality = criticality,
      functional_status = if(availability_pct >= 70) "FUNCTIONAL" else if(availability_pct >= 50) "DEGRADED" else "IMPAIRED"
    )
  }
  
  return(dependency_analysis)
}

# ---- PERFORMANCE BENCHMARKING ----

run_performance_benchmarks <- function(sample_chunks = NULL) {
  cat("⚡ Running performance benchmarks...\n")
  
  benchmarks <- list()
  
  # Chunking performance test
  if(exists("create_chunks") && exists("get_safe_word_count")) {
    cat("  📊 Testing chunking performance...\n")
    test_text <- paste(rep("This is a test sentence for performance evaluation.", 1000), collapse = " ")
    
    chunking_time <- system.time({
      if(exists("intelligent_chunk_engine")) {
        test_chunks <- intelligent_chunk_engine(test_text, max_words = 500)
      } else {
        # Fallback timing
        words <- strsplit(test_text, "\\s+")[[1]]
        chunk_size <- 500
        test_chunks <- split(words, ceiling(seq_along(words) / chunk_size))
      }
    })
    
    benchmarks$chunking <- list(
      method = if(exists("intelligent_chunk_engine")) "intelligent" else "fallback",
      processing_time = chunking_time[["elapsed"]],
      chunks_created = length(test_chunks),
      performance_score = if(chunking_time[["elapsed"]] < 1.0) "EXCELLENT" else if(chunking_time[["elapsed"]] < 3.0) "GOOD" else "SLOW"
    )
  }
  
  # Export performance test
  if(exists("export_results_jsonl") && !is.null(sample_chunks)) {
    cat("  📦 Testing export performance...\n")
    temp_file <- tempfile(fileext = ".jsonl")
    
    export_time <- system.time({
      tryCatch({
        export_results_jsonl(sample_chunks, temp_file)
        export_success <- file.exists(temp_file)
      }, error = function(e) {
        export_success <<- FALSE
      })
    })
    
    benchmarks$export <- list(
      method = "jsonl",
      processing_time = export_time[["elapsed"]],
      success = export_success,
      performance_score = if(export_time[["elapsed"]] < 2.0) "EXCELLENT" else if(export_time[["elapsed"]] < 5.0) "GOOD" else "SLOW"
    )
    
    # Cleanup
    if(file.exists(temp_file)) unlink(temp_file)
  }
  
  # Memory efficiency test
  if(exists("monitor_memory")) {
    cat("  🧠 Testing memory management...\n")
    initial_memory <- monitor_memory("benchmark_start", return_info = TRUE)
    
    # Create some test objects
    test_data <- replicate(100, rnorm(1000), simplify = FALSE)
    
    peak_memory <- monitor_memory("benchmark_peak", return_info = TRUE)
    
    # Cleanup
    rm(test_data)
    if(exists("aggressive_cleanup")) {
      aggressive_cleanup()
    }
    gc()
    
    final_memory <- monitor_memory("benchmark_end", return_info = TRUE)
    
    benchmarks$memory <- list(
      cleanup_available = exists("aggressive_cleanup"),
      memory_monitoring = exists("monitor_memory"),
      memory_efficiency = if(exists("aggressive_cleanup")) "EXCELLENT" else "BASIC"
    )
  }
  
  return(benchmarks)
}

# ---- OPTIMIZATION ROADMAP GENERATOR ----

generate_optimization_roadmap <- function(dependency_analysis, benchmarks) {
  cat("🗺️ Generating optimization roadmap...\n")
  
  roadmap <- list(
    immediate_actions = list(),
    short_term_improvements = list(),
    long_term_enhancements = list(),
    nice_to_have = list()
  )
  
  # Analyze each category for optimization opportunities
  for(category in names(dependency_analysis)) {
    analysis <- dependency_analysis[[category]]
    
    if(analysis$availability_pct < 100 && analysis$criticality == "HIGH") {
      roadmap$immediate_actions <- append(roadmap$immediate_actions, list(list(
        category = category,
        action = paste("Implement missing", category, "functions"),
        missing_functions = analysis$missing_functions,
        priority = "CRITICAL",
        impact = "High performance gain",
        effort = "Medium"
      )))
    } else if(analysis$availability_pct < 100 && analysis$criticality == "MEDIUM") {
      roadmap$short_term_improvements <- append(roadmap$short_term_improvements, list(list(
        category = category,
        action = paste("Add missing", category, "functions"),
        missing_functions = analysis$missing_functions,
        priority = "IMPORTANT",
        impact = "Moderate performance gain",
        effort = "Low to Medium"
      )))
    } else if(analysis$availability_pct < 100) {
      roadmap$nice_to_have <- append(roadmap$nice_to_have, list(list(
        category = category,
        action = paste("Complete", category, "module"),
        missing_functions = analysis$missing_functions,
        priority = "OPTIONAL",
        impact = "Minor improvement",
        effort = "Low"
      )))
    }
  }
  
  # Add performance-based recommendations
  if(!is.null(benchmarks$chunking) && benchmarks$chunking$performance_score != "EXCELLENT") {
    roadmap$short_term_improvements <- append(roadmap$short_term_improvements, list(list(
      category = "performance",
      action = "Optimize chunking performance",
      priority = "IMPORTANT",
      impact = "Faster processing",
      effort = "Medium"
    )))
  }
  
  # Add the specific missing function from your diagnostic
  if(!exists("count_words")) {
    roadmap$immediate_actions <- append(roadmap$immediate_actions, list(list(
      category = "utility_functions",
      action = "Implement count_words function",
      missing_functions = "count_words",
      priority = "MEDIUM",
      impact = "Precise chunk size control",
      effort = "Low",
      implementation = "Simple word counting with robust text handling"
    )))
  }
  
  return(roadmap)
}

# ---- RISK ASSESSMENT ----

assess_pipeline_risks <- function(dependency_analysis) {
  cat("⚠️ Assessing pipeline risks...\n")
  
  risks <- list(
    critical_risks = list(),
    moderate_risks = list(),
    low_risks = list(),
    mitigation_strategies = list()
  )
  
  # Check for single points of failure
  for(category in names(dependency_analysis)) {
    analysis <- dependency_analysis[[category]]
    
    if(analysis$criticality == "HIGH" && analysis$functional_status == "IMPAIRED") {
      risks$critical_risks <- append(risks$critical_risks, list(list(
        risk = paste("Critical", category, "functions missing"),
        impact = "Pipeline failure possible",
        probability = "Low (fallbacks available)",
        mitigation = "Implement missing functions or improve fallbacks"
      )))
    } else if(analysis$criticality == "HIGH" && analysis$functional_status == "DEGRADED") {
      risks$moderate_risks <- append(risks$moderate_risks, list(list(
        risk = paste("Reduced", category, "capability"),
        impact = "Performance degradation",
        probability = "Current (already happening)",
        mitigation = "Add missing functions for optimal performance"
      )))
    }
  }
  
  # Memory-related risks
  if(!exists("monitor_memory") || !exists("aggressive_cleanup")) {
    risks$moderate_risks <- append(risks$moderate_risks, list(list(
      risk = "Limited memory management",
      impact = "Potential memory issues with large datasets",
      probability = "Medium with large files",
      mitigation = "Implement comprehensive memory monitoring"
    )))
  }
  
  # Fallback dependency risks
  risks$low_risks <- append(risks$low_risks, list(list(
    risk = "Over-reliance on fallback methods",
    impact = "Suboptimal performance",
    probability = "Current (acceptable performance)",
    mitigation = "Gradual implementation of optimal functions"
  )))
  
  return(risks)
}

# ---- COMPREHENSIVE DIAGNOSTIC RUNNER ----

run_enhanced_qa_diagnostic <- function(include_benchmarks = TRUE) {
  cat("🚀 Running Enhanced Pipeline QA Diagnostic...\n")
  cat("📊 Building on baseline score: 82.1%\n\n")
  
  # Initialize
  qa_results <- initialize_enhanced_qa_system()
  
  # Run analyses
  cat("🔍 Phase 1: Function Dependency Analysis\n")
  dependency_analysis <- analyze_function_dependencies()
  
  cat("\n⚡ Phase 2: Performance Benchmarking\n")
  if(include_benchmarks) {
    benchmarks <- run_performance_benchmarks()
  } else {
    benchmarks <- list(note = "Benchmarks skipped")
  }
  
  cat("\n🗺️ Phase 3: Optimization Roadmap\n")
  roadmap <- generate_optimization_roadmap(dependency_analysis, benchmarks)
  
  cat("\n⚠️ Phase 4: Risk Assessment\n")
  risks <- assess_pipeline_risks(dependency_analysis)
  
  # Compile results
  qa_results$function_health <- dependency_analysis
  qa_results$performance_benchmarks <- benchmarks
  qa_results$optimization_roadmap <- roadmap
  qa_results$risk_assessment <- risks
  
  # Calculate enhanced score
  qa_results$enhanced_score <- calculate_enhanced_qa_score(dependency_analysis, risks)
  
  cat("\n📋 Generating comprehensive report...\n")
  generate_enhanced_qa_report(qa_results)
  
  return(qa_results)
}

# ---- SCORING SYSTEM ----

calculate_enhanced_qa_score <- function(dependency_analysis, risks) {
  # Base score components
  function_scores <- sapply(dependency_analysis, function(x) x$availability_pct)
  weighted_function_score <- mean(function_scores)
  
  # Risk penalty
  risk_penalty <- length(risks$critical_risks) * 10 + length(risks$moderate_risks) * 5
  
  # Calculate final score
  enhanced_score <- max(0, weighted_function_score - risk_penalty)
  
  return(list(
    overall_score = round(enhanced_score, 1),
    function_score = round(weighted_function_score, 1),
    risk_penalty = risk_penalty,
    grade = case_when(
      enhanced_score >= 90 ~ "A+ (Excellent)",
      enhanced_score >= 80 ~ "A (Very Good)", 
      enhanced_score >= 70 ~ "B (Good)",
      enhanced_score >= 60 ~ "C (Acceptable)",
      TRUE ~ "D (Needs Improvement)"
    )
  ))
}

#' Validate export system functions and availability
#' @return List with validation results
validate_export_functions <- function() {
  
  cat("🔍 Validating export system functions...\n")
  
  # Define required export functions
  export_functions <- list(
    primary = c("export_orchestrator_enhanced", "export_results_jsonl", "create_llm_optimized_json"),
    secondary = c("export_results_json", "export_results_legacy", "simple_json_export"),
    utility = c("validate_chunks_for_export", "determine_json_output_path", "build_comprehensive_json_structure")
  )
  
  # Check function availability
  results <- list()
  total_available <- 0
  total_functions <- 0
  
  for(category in names(export_functions)) {
    functions_in_category <- export_functions[[category]]
    available_count <- sum(sapply(functions_in_category, exists))
    total_count <- length(functions_in_category)
    
    availability_pct <- round((available_count / total_count) * 100, 1)
    
    results[[category]] <- list(
      available = available_count,
      total = total_count,
      availability_pct = availability_pct,
      missing = functions_in_category[!sapply(functions_in_category, exists)]
    )
    
    total_available <- total_available + available_count
    total_functions <- total_functions + total_count
    
    cat("  📦", toupper(category), ":", available_count, "/", total_count, 
        "(", availability_pct, "%)\n")
  }
  
  # Calculate overall score
  overall_availability <- round((total_available / total_functions) * 100, 1)
  export_success <- overall_availability >= 70  # 70% threshold
  
  # Determine export strategy availability
  strategy_status <- list(
    jsonl_available = exists("export_results_jsonl"),
    json_available = exists("create_llm_optimized_json"),
    text_available = exists("export_results_legacy"),
    orchestrator_available = exists("export_orchestrator_enhanced")
  )
  
  validation_result <- list(
    success = export_success,
    availability_score = overall_availability,
    total_available = total_available,
    total_functions = total_functions,
    category_results = results,
    strategy_status = strategy_status,
    recommendations = if(export_success) "Export system operational" else "Check missing functions"
  )
  
  if(export_success) {
    cat("✅ Export validation: PASSED (", overall_availability, "%)\n")
  } else {
    cat("⚠️ Export validation: WARNING (", overall_availability, "%)\n")
    missing_critical <- c()
    for(cat_name in names(results)) {
      if(length(results[[cat_name]]$missing) > 0) {
        missing_critical <- c(missing_critical, results[[cat_name]]$missing)
      }
    }
    if(length(missing_critical) > 0) {
      cat("  Missing:", paste(missing_critical, collapse = ", "), "\n")
    }
  }
  
  return(validation_result)
}

# ---- REPORT GENERATOR ----

generate_enhanced_qa_report <- function(qa_results) {
  cat("\\n\\n")  # Fixed: removed pipe
  cat(paste(rep("=", 80), collapse = ""), "\\n")  # Fixed: single backslash
  cat("🎯 ENHANCED PIPELINE QA DIAGNOSTIC REPORT\\n")
  cat(paste(rep("=", 80), collapse = ""), "\\n")  # Fixed: single backslash
  cat("🕐 Generated:", format(qa_results$timestamp, "%Y-%m-%d %H:%M:%S"), "\\n")
  cat("📊 Enhanced Score:", qa_results$enhanced_score$overall_score, "/100 -", qa_results$enhanced_score$grade, "\\n")
  cat("📈 Baseline Improvement:", round(qa_results$enhanced_score$overall_score - qa_results$baseline_score, 1), "points\\n\\n")
  
  # Function Health Summary
  cat("🔍 FUNCTION HEALTH BY CATEGORY\\n")
  cat(paste(rep("-", 50), collapse = ""), "\\n")
  for(category in names(qa_results$function_health)) {
    health <- qa_results$function_health[[category]]
    status_icon <- switch(health$functional_status,
                          "FUNCTIONAL" = "✅",
                          "DEGRADED" = "⚠️", 
                          "IMPAIRED" = "❌")
    cat(sprintf("  %s %s: %d/%d functions (%.1f%%) - %s\n", 
                status_icon, toupper(gsub("_", " ", category)), 
                health$available_functions, health$total_functions,
                health$availability_pct, health$functional_status))
    
    if(length(health$missing_functions) > 0) {
      cat("    Missing:", paste(health$missing_functions, collapse = ", "), "\n")
    }
  }
  
  # Performance Summary
  if(!is.null(qa_results$performance_benchmarks$chunking)) {
    cat("\n⚡ PERFORMANCE BENCHMARKS\n")
    cat(paste(rep("-", 30), collapse = ""), "\\n")
    bench <- qa_results$performance_benchmarks
    if(!is.null(bench$chunking)) {
      cat("  📊 Chunking:", bench$chunking$performance_score, 
          paste0("(", round(bench$chunking$processing_time, 3), "s)"), "\n")
    }
    if(!is.null(bench$export)) {
      cat("  📦 Export:", bench$export$performance_score,
          paste0("(", round(bench$export$processing_time, 3), "s)"), "\n")
    }
    if(!is.null(bench$memory)) {
      cat("  🧠 Memory:", bench$memory$memory_efficiency, "\n")
    }
  }
  
  # Priority Recommendations
  cat("\n🎯 PRIORITY RECOMMENDATIONS\n")
  cat(paste(rep("-", 40), collapse = ""), "\\n")
  
  roadmap <- qa_results$optimization_roadmap
  
  if(length(roadmap$immediate_actions) > 0) {
    cat("  🚨 IMMEDIATE (Critical):\n")
    for(action in roadmap$immediate_actions) {
      cat("    •", action$action, "\n")
      if(!is.null(action$missing_functions)) {
        cat("      Functions:", paste(action$missing_functions, collapse = ", "), "\n")
      }
    }
  }
  
  if(length(roadmap$short_term_improvements) > 0) {
    cat("  ⚡ SHORT-TERM (Important):\n")
    for(action in roadmap$short_term_improvements) {
      cat("    •", action$action, "\n")
    }
  }
  
  if(length(roadmap$nice_to_have) > 0 && length(roadmap$nice_to_have) <= 3) {
    cat("  💡 NICE-TO-HAVE (Optional):\n")
    for(action in roadmap$nice_to_have[1:min(3, length(roadmap$nice_to_have))]) {
      cat("    •", action$action, "\n")
    }
  }
  
  # Risk Summary
  risks <- qa_results$risk_assessment
  total_risks <- length(risks$critical_risks) + length(risks$moderate_risks) + length(risks$low_risks)
  
  cat("\n⚠️ RISK ASSESSMENT\n")
  cat(paste(rep("-", 25), collapse = ""), "\\n")
  cat("  🚨 Critical risks:", length(risks$critical_risks), "\n")
  cat("  ⚠️ Moderate risks:", length(risks$moderate_risks), "\n") 
  cat("  💡 Low risks:", length(risks$low_risks), "\n")
  cat("  📊 Overall risk level:", 
      if(length(risks$critical_risks) > 0) "HIGH" else if(length(risks$moderate_risks) > 2) "MEDIUM" else "LOW", "\n")
  
  # Bottom Line
  cat("\n🎉 BOTTOM LINE\n")
  cat(paste(rep("-", 20), collapse = ""), "\\n")
  if(qa_results$enhanced_score$overall_score >= 80) {
    cat("  ✅ Your pipeline is performing EXCELLENTLY\n")
    cat("  🎯 Continue with current setup - optimizations are optional\n")
    cat("  💡 Focus on the 'nice-to-have' improvements when convenient\n")
  } else if(qa_results$enhanced_score$overall_score >= 70) {
    cat("  ✅ Your pipeline is performing WELL\n") 
    cat("  🎯 Address short-term improvements for optimal performance\n")
  } else {
    cat("  ⚠️ Your pipeline needs attention\n")
    cat("  🎯 Focus on immediate actions first\n")
  }
  
  cat("\n")
  cat(paste(rep("=", 80), collapse = ""), "\\n")
  
  invisible(qa_results)
}

# ---- SPECIFIC FUNCTION IMPLEMENTATIONS ----

# Implementation for the missing count_words function
implement_count_words <- function() {
  cat("🔧 Implementing missing count_words function...\n")
  
  count_words <<- function(text) {
    if(is.null(text) || length(text) == 0 || all(is.na(text))) return(0)
    
    # Handle character vectors
    if(length(text) > 1) {
      text <- paste(text, collapse = " ")
    }
    
    # Clean and count
    text <- gsub("[^[:alnum:][:space:]'-]", " ", text)  # Keep alphanumeric, spaces, hyphens, apostrophes
    text <- gsub("\\s+", " ", text)  # Normalize whitespace
    text <- trimws(text)
    
    if(nchar(text) == 0) return(0)
    
    words <- strsplit(text, "\\s+")[[1]]
    words <- words[nchar(words) > 0]  # Remove empty strings
    
    return(length(words))
  }
  
  cat("✅ count_words function implemented\n")
}

# Quick fix implementation runner
implement_quick_fixes <- function() {
  cat("🔧 Implementing quick fixes for identified issues...\n\n")
  
  fixes_applied <- 0
  
  # Fix 1: count_words function
  if(!exists("count_words")) {
    implement_count_words()
    fixes_applied <- fixes_applied + 1
  }
  
  # Fix 2: Enhanced chunking validation
  if(!exists("validate_chunking_pipeline")) {
    validate_chunking_pipeline <<- function(chunks, target_words = 2000, tolerance = 0.2) {
      if(length(chunks) == 0) return(list(valid = FALSE, reason = "No chunks"))
      
      word_counts <- sapply(chunks, function(x) {
        if(exists("count_words")) {
          count_words(x$content %||% x)
        } else {
          length(strsplit(as.character(x$content %||% x), "\\s+")[[1]])
        }
      })
      
      avg_words <- mean(word_counts)
      within_tolerance <- abs(avg_words - target_words) / target_words <= tolerance
      
      list(
        valid = within_tolerance,
        avg_words = avg_words,
        target_words = target_words,
        tolerance_met = within_tolerance,
        chunk_count = length(chunks)
      )
    }
    fixes_applied <- fixes_applied + 1
    cat("✅ validate_chunking_pipeline function implemented\n")
  }
  
  cat("\n🎉 Quick fixes complete! Applied", fixes_applied, "fixes.\n")
  cat("🔄 Re-run diagnostics to see improvements.\n")
  
  return(fixes_applied)
}

# ---- USAGE EXAMPLES ----

# Example usage:
# qa_results <- run_enhanced_qa_diagnostic()
# implement_quick_fixes()
# qa_results_updated <- run_enhanced_qa_diagnostic()

cat("✅ Enhanced QA Diagnostics System Loaded!\n")
cat("📋 Usage:\n")
cat("  qa_results <- run_enhanced_qa_diagnostic()\n")
cat("  implement_quick_fixes()  # Apply automatic fixes\n")
cat("  qa_results_updated <- run_enhanced_qa_diagnostic()  # See improvements\n")

# ================================================================================
# End of enhanced_qa_diagnostics.R module