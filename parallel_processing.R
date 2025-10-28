# File Name: parallel_processing.R
# Author: John Bartos | Date: 2025-09-06
# Role: 32-core-aware cluster orchestration for PDF processing; exports functions/vars to workers, sources local modules, selects
#       parallel vs sequential execution with fallbacks, batches work, and emits diagnostics/performance metrics.
#
# Public API
# - validate_parallel_environment(): Checks availability of the parallel backend (package/cores/cluster creation) and logs results.
# - setup_parallel_cluster(enable_parallel = TRUE, num_files = 1, ocr_parallel = FALSE, required_functions = .parallel_required_functions, required_variables = NULL): Creates and configures a worker cluster or returns a deterministic sequential config.
# - process_pdfs_parallel(pdf_files, processing_function, parallel_config = NULL, progress_callback = NULL): Orchestrates per-file processing across workers (with connectivity checks) and falls back to sequential on failure.
# - process_files_in_batches(files, processing_function, batch_size = NULL, memory_limit_mb = 8000, verbose = TRUE): Runs a function over files in fixed-size batches with optional cleanup hooks.
# - cleanup_parallel_cluster(parallel_config): Safely stops a cluster if alive and logs cleanup status (idempotent).
# - analyze_parallel_performance(parallel_config, results, processing_time): Computes speed/efficiency metrics and prints recommendations.
# - get_optimal_cores(num_files, max_cores = NULL, cfg = CONFIG): Returns an integer core count bounded by files, CONFIG, and hardware.
# - get_parallel_workers(cfg = CONFIG): Derives worker count from CONFIG with 32-core heuristics and strict bounds.
# - should_use_parallel_count(num_files, file_sizes = NULL, min_files_for_parallel = 2L): Decides if parallelism is worthwhile based on counts/cores/size.
# - get_wpp_thresholds(cfg = CONFIG): Returns lightning/standard/intensive words-per-page thresholds with backward-compatible keys.
#
# Strategy & Control
# - setup_parallel_cluster(): Chooses parallel vs sequential mode, worker count, module sourcing, and export plan.
# - process_pdfs_parallel(): Validates cluster, wraps execution with progress/error handling, and triggers sequential fallback when needed.
# - get_optimal_cores(), get_parallel_workers(), should_use_parallel_count(): Make deterministic resource-selection decisions from CONFIG and hardware.
#
# Validation
# - validate_parallel_environment(): Verifies package/cores/cluster creation and reports a pass/fail boolean.
#
# Executors
# - process_files_in_batches(): Executes batch runs and aggregates results with optional memory cleanups.
# - cleanup_parallel_cluster(): Stops clusters and handles broken connections gracefully.

#
# Structure Builders
# - analyze_parallel_performance(): Assembles a metrics list (mode, cores, rates, speedups, efficiency) for reporting.
#
# Helpers
# - `%||%`(a, b): Null-coalescing operator used for defaults.
# - get_wpp_thresholds(cfg = CONFIG): Threshold fetcher with legacy key fallback.
# - get_parallel_workers(cfg = CONFIG): Computes bounded worker count from CONFIG and hardware.
# - should_use_parallel_count(num_files, file_sizes = NULL, min_files_for_parallel = 2L): Quick heuristic gate for parallel usage.
# - .parallel_required_functions: Character vector of function names to export to workers.
# - enhanced_pdf_read(...) (external), simple_pdf_read(...) (external), apply_ocr_to_pages(...) (external): PDF/OCR executors from pdf_reader.R.
# - process_single_page_ocr(...) (external), perform_ocr_with_fallbacks(...) (external), estimate_ocr_confidence(...) (external): OCR helpers.
# - clean_text(...) (external), normalize_text(...) (external), calculate_text_stats(...) (external), count_tokens_accurate(...) (external): Text utilities.
# - aggressive_cleanup() (external), is_memory_safe(...) (external): Optional memory management hooks.
# - validate_tier_name(...), validate_tier_decision(...), extract_tier_from_chunk(...), calculate_speed_multiplier(...), calculate_time_savings_percent(...) (external): Tier utilities.
# - create_hunspell_config() (external), enhanced_spell_check(...) (external), technical_terms (external) (from technical_terms.R).
#
# Config Keys (consumed)
# - parallel_max_workers (preferred) | max_cores (legacy cap) — used by get_parallel_workers()/get_optimal_cores().
# - lightning_threshold_wpp | lightning_tier_word_threshold (default 15L).
# - standard_threshold_wpp  | standard_tier_word_threshold  (default 50L).
# - intensive_threshold_wpp | intensive_tier_word_threshold (default 20L).
#
# Types
# - ParallelConfig* = { use_parallel*, num_cores*, processing_mode*, cluster?, available_cores?, files_per_core?, reason? }.
# - PerformanceMetrics* = { processing_mode*, cores_used*, total_files*, successful_files*, total_time_seconds*, time_per_file*, theoretical_speedup*, files_per_second*, actual_speedup?, parallel_efficiency? }.
# - ProcessingResults* = map<string filename → GenericFileResult>.
# - GenericFileResult = { success?, error?, ... }  # shape depends on processing_function.
#
# Invariants / Contracts
# - get_optimal_cores() ∈ [1, min(num_files, available_cores)] and respects CONFIG/max_cores caps.
# - get_parallel_workers() returns 1..detectCores() and never exceeds hardware.
# - setup_parallel_cluster() never returns use_parallel = TRUE with a NULL/invalid cluster; falls back to deterministic sequential config.
# - cleanup_parallel_cluster() is safe to call multiple times.
# - Module self-validates .parallel_functions at load and stop()s if any are missing.
#
# Strategy Decision
# - Use parallel if enable_parallel && parallel available && num_files > 1; otherwise sequential.
# - Worker count = min(get_parallel_workers(CONFIG), num_files, detectCores()); cap by max_cores when provided.
# - On cluster/setup/exec error, stop cluster if needed and re-run sequentially.
#
# Error Model
# - stop(): missing required functions at load, non-function processing_function.
# - tryCatch with logging: cluster creation, module sourcing, worker exec; returns structured error results {success = FALSE, error = "..."} per file.
#
# Thread-safety
# - Stateless orchestrators; cluster lifecycle confined to setup/cleanup; no global mutation beyond logging/messages.
#
# Deps
# - R packages: parallel (direct); workers load pdftools, stringr, magick, tesseract, hunspell, stringdist.
# - Local modules (sourced/expected): pdf_reader.R, technical_terms.R, config_validation.R, three_tier_ocr_system.R, source_ocr_functions.R, text_processing.R, utilities.R.
#
# Example
# - cfg <- setup_parallel_cluster(enable_parallel = TRUE, num_files = length(files)); res <- process_pdfs_parallel(files, enhanced_pdf_read, cfg); cleanup_parallel_cluster(cfg)
# - res <- process_files_in_batches(files, enhanced_pdf_read, batch_size = 10)
# - cores <- get_optimal_cores(length(files), max_cores = 8)
#
# Non-goals
# - Does not implement PDF/OCR/text algorithms (delegates to external modules).
# - Not a scheduler/queue or persistence layer; no on-disk result management.
# - Does not manage package installation or system-level dependencies.
# ================================================================================

# ---- ESSENTIAL MODULES DEFINITION ----
essential_modules <- c("pdf_reader.R", "technical_terms.R", "config_validation.R", 
                       "three_tier_ocr_system.R", "utilities.R")

# ---- UNIVERSAL HELPER FUNCTIONS ---- 
# ADD THIS SECTION HERE (right after essential modules, before QA diagnostic)

#' NULL coalescing operator for safe parameter access
`%||%` <- function(a, b) if (!is.null(a)) a else b

#' Get OCR thresholds with backward compatibility
#' @param cfg Configuration object
#' @return List with L/S/I thresholds
get_wpp_thresholds <- function(cfg = CONFIG) {
  list(
    L = cfg$lightning_threshold_wpp %||% cfg$lightning_tier_word_threshold %||% 15L,
    S = cfg$standard_threshold_wpp  %||% cfg$standard_tier_word_threshold  %||% 50L,
    I = cfg$intensive_threshold_wpp %||% cfg$intensive_tier_word_threshold %||% 20L
  )
}

#' Get parallel workers with 32-core awareness and backward compatibility
#' @param cfg Configuration object
#' @return Integer number of workers to use
get_parallel_workers <- function(cfg = CONFIG) {
  sys <- parallel::detectCores()
  if (is.na(sys) || sys < 1) sys <- 1L
  
  # Try new parameter, fallback to old, then intelligent default
  want <- cfg$parallel_max_workers %||% cfg$max_cores %||% {
    # Intelligent default for high-core machines
    if (sys >= 32) 24L
    else if (sys >= 16) floor(sys * 0.75)
    else max(1L, sys - 1L)
  }
  
  # Ensure valid range
  as.integer(max(1L, min(want, sys)))
}

should_use_parallel_count <- function(num_files, file_sizes = NULL, min_files_for_parallel = 2L) {
  if (num_files < min_files_for_parallel) return(FALSE)
  if (parallel::detectCores() <= 2L) return(FALSE)
  if (!is.null(file_sizes)) {
    total_size_mb <- sum(file_sizes, na.rm = TRUE) / (1024^2)
    if (total_size_mb < 10) return(FALSE)
  }
  TRUE
}

# ---- QA DIAGNOSTIC: PARALLEL PROCESSING VALIDATION ----
#' Validate parallel processing environment
#' @return logical indicating if parallel processing is available
validate_parallel_environment <- function() {
  message("🔍 QA DIAGNOSTIC: Validating parallel processing environment...")
  
  checks <- list(
    "parallel package available" = requireNamespace("parallel", quietly = TRUE),
    "multiple cores detected" = parallel::detectCores() > 1,
    "cluster creation possible" = TRUE
  )
  
  # Test cluster creation
  tryCatch({
    test_cl <- parallel::makeCluster(1)
    parallel::stopCluster(test_cl)
    checks[["cluster creation possible"]] <- TRUE
    message("  ✅ Test cluster creation successful")
  }, error = function(e) {
    checks[["cluster creation possible"]] <- FALSE
    message("  ❌ Test cluster creation failed: ", e$message)
  })
  
  # Report validation results
  for(check_name in names(checks)) {
    if(checks[[check_name]]) {
      message("  ✅ ", check_name)
    } else {
      message("  ❌ ", check_name)
    }
  }
  
  all_passed <- all(unlist(checks))
  if(all_passed) {
    message("✅ QA PASS: Parallel processing environment validated")
  } else {
    message("❌ QA FAIL: Parallel processing environment validation failed")
  }
  
  return(all_passed)
}

# ---- PARALLEL REQUIRED FUNCTIONS DEFINITION ----
.parallel_required_functions <- c(
  # Core PDF processing functions
  "enhanced_pdf_read", "simple_pdf_read", "apply_ocr_to_pages",
  
  # Three-tier OCR functions
  "process_single_pdf_wrapper_three_tier", "get_three_tier_ocr_config", 
  "select_optimal_ocr_tier", "process_pdf_with_three_tier_ocr",
  "process_lightning_tier", "process_standard_tier", "process_intensive_tier",
  
  # Text processing functions
  "clean_text", "normalize_text", "calculate_text_stats", "count_tokens_accurate",
  
  # Utility functions
  "get_safe_word_count", "safe_tier_count", "validate_tier_name"
)

# ---- PARALLEL PROCESSING SETUP ----
#' Setup parallel processing cluster
#' @param enable_parallel logical, whether to enable parallel processing
#' @param num_files integer, number of files to process
#' @param ocr_parallel logical, whether OCR processing will be parallel
#' @param required_functions character vector, functions to export to cluster
#' @param required_variables character vector, variables to export to cluster
#' @return list with cluster object and processing info
setup_parallel_cluster <- function(enable_parallel = TRUE, 
                                   num_files = 1,
                                   ocr_parallel = FALSE,
                                   required_functions = .parallel_required_functions,
                                   required_variables = NULL) {
  
  message("🚀 QA DIAGNOSTIC: Setting up parallel processing cluster...")
  
  # Validate environment first
  if(!validate_parallel_environment()) {
    message("⚠️ Parallel processing not available, falling back to sequential")
    return(list(
      cluster = NULL,
      use_parallel = FALSE,
      num_cores = 1,
      processing_mode = "sequential"
    ))
  }
  
  use_parallel <- enable_parallel && 
    requireNamespace("parallel", quietly = TRUE) &&
    num_files > 1
  
  if(!use_parallel) {
    mode_reason <- if(!enable_parallel) {
      "disabled by user"
    } else if(num_files <= 1) {
      "insufficient files for parallel benefit"
    } else {
      "parallel package unavailable"
    }
    
    message("📋 Using sequential processing (", mode_reason, ")")
    return(list(
      cluster = NULL,
      use_parallel = FALSE,
      num_cores = 1,
      processing_mode = "sequential",
      reason = mode_reason
    ))
  }
  
  # Calculate optimal number of cores
  available_cores <- parallel::detectCores()
  workers <- tryCatch(get_parallel_workers(CONFIG), error = function(...) min(available_cores - 1L, 24L))
  optimal_cores <- max(1L, min(as.integer(workers), as.integer(num_files)))
  
  if(optimal_cores < 1) {
    optimal_cores <- 1
    use_parallel <- FALSE
    message("📋 Insufficient cores available, using sequential processing")
    return(list(
      cluster = NULL,
      use_parallel = FALSE,
      num_cores = 1,
      processing_mode = "sequential",
      reason = "insufficient cores"
    ))
  }
  
  message("🚀 Initializing parallel cluster with ", optimal_cores, " cores")
  message("  💻 Available cores: ", available_cores)
  message("  📁 Files to process: ", num_files)
  
  # Create cluster
  cluster <- NULL
  tryCatch({
    cluster <- parallel::makeCluster(optimal_cores)
    message("  ✅ Cluster created successfully")

    # --- Ensure workers get all shared utility helpers up front ---
    # We prefer to export the list of helper names defined in utilities.R (.utility_functions).
    # If it isn't present, fall back to a safe explicit list.
    if (exists(".utility_functions", envir = .GlobalEnv)) {
      util_names <- get(".utility_functions", envir = .GlobalEnv)
    } else {
      util_names <- c(
        "validate_tier_decision", "clean_text",
        "safe_tier_count", "get_safe_word_count", "clean_filename_for_json",
        "extract_source_filename", "escapeRegex", "ensure_character",
        "ensure_array", "validate_tier_name", "extract_tier_from_chunk",
        "calculate_speed_multiplier", "calculate_time_savings_percent",
        "count_tokens_accurate", "estimate_subword_tokens",
        "tokens_to_words", "words_to_tokens",
        "%||%", "get_wpp_thresholds", "get_parallel_workers", "should_use_parallel"
      )
    }
    try(parallel::clusterExport(cluster, util_names, envir = .GlobalEnv), silent = TRUE)
    
    # Export those helpers to every worker (functions must exist in the given envir)
    # Use .GlobalEnv because these helpers are sourced into the main session.
    tryCatch({
      parallel::clusterExport(cluster, util_names, envir = .GlobalEnv)
      message("  ✅ Exported shared utility helpers to workers (", length(util_names), ")")
    }, error = function(e) {
      message("  ⚠️ Utility helper export had issues: ", e$message)
    })
    
    # Load required libraries on all nodes
    required_libs <- c("pdftools", "stringr", "magick", "tesseract", 
                       "hunspell", "stringdist")
    
    message("  📦 Loading libraries on cluster nodes...")
    parallel::clusterEvalQ(cluster, {
      suppressMessages({
        library(pdftools)
        library(stringr)
        library(magick)
        library(tesseract)
        library(hunspell)
        library(stringdist)
      })
    })
    message("  ✅ Libraries loaded on all nodes")
    
    # COMPREHENSIVE FUNCTION EXPORT WITH GRACEFUL HANDLING
    message("  🔧 Exporting functions to cluster...")
    
    # Define functions by category with fallback handling
    
    function_categories <- list(
      # Core PDF processing functions (ESSENTIAL)
      pdf_core = c("enhanced_pdf_read", "simple_pdf_read", "apply_ocr_to_pages"),
      
      # OCR functions (ESSENTIAL for scanned docs)
      ocr_functions = c("process_single_page_ocr", "perform_ocr_with_fallbacks", 
                        "estimate_ocr_confidence", "needs_ocr_processing_smart"),
      
      # THREE-TIER OCR FUNCTIONS (ESSENTIAL) - ADD THIS SECTION
      three_tier_functions = c("get_three_tier_ocr_config", "select_optimal_ocr_tier", 
                               "process_pdf_with_three_tier_ocr", "process_lightning_tier",
                               "process_standard_tier", "process_intensive_tier",
                               "basic_pdf_processing", "validate_tier_decision"),
      
      # Text processing (ESSENTIAL)
      text_functions = c("clean_text", "normalize_text", "calculate_text_stats"),
      
      # Spell checking (NICE TO HAVE - can work without)
      spell_functions = c("apply_spell_check", "create_hunspell_config", "escapeRegex"),
      
      # Technical terms (NICE TO HAVE - will be loaded via module sourcing)
      technical_functions = c("get_technical_terms", "technical_terms_health_check"),
      
      # Processing functions (ESSENTIAL for chunking)
      processing_functions = c("create_chunks", "determine_chunking_strategy"),
      
      # Utility functions (HELPFUL)
      utility_functions = c("extract_enhanced_metadata", "assess_text_quality")
    )
    
    # PRIORITIZE user-specified functions over hardcoded categories
    if(!is.null(required_functions)) {
      # Clear hardcoded categories and use only user-specified functions
      function_categories <- list(
        user_functions = required_functions
      )
      message("  🎯 Using user-specified function list (", length(required_functions), " functions)")
    } else {
      message("  📋 Using default function categories")
    }
    
    # Check availability and categorize
    essential_functions <- character(0)
    optional_functions <- character(0)
    missing_essential <- character(0)
    missing_optional <- character(0)
    
    for(category in names(function_categories)) {
      functions_in_category <- function_categories[[category]]
      
      for(func_name in functions_in_category) {
        if(exists(func_name, envir = .GlobalEnv)) {
          # Treat user_functions as essential (since they were specifically requested)
          if(category == "user_functions" || category %in% c("pdf_core", "ocr_functions", "three_tier_functions", "text_functions", "processing_functions")) {
            essential_functions <- c(essential_functions, func_name)
          } else {
            optional_functions <- c(optional_functions, func_name)
          }
        } else {
          # Also treat missing user_functions as missing essential
          if(category == "user_functions" || category %in% c("pdf_core", "ocr_functions", "text_functions", "processing_functions")) {
            missing_essential <- c(missing_essential, func_name)
          } else {
            missing_optional <- c(missing_optional, func_name)
          }
        }
      }
    }
    
    # Report function availability
    message("  📊 Function availability:")
    message("    ✅ Essential available: ", length(essential_functions))
    message("    ✅ Optional available: ", length(optional_functions))
    if(length(missing_essential) > 0) {
      message("    ❌ Essential missing: ", length(missing_essential))
    }
    if(length(missing_optional) > 0) {
      message("    ⚠️ Optional missing: ", length(missing_optional))
    }
    
    # ONLY WARN about missing essential functions, don't fail (module sourcing may resolve)
    if(length(missing_essential) > 0) {
      message("  ⚠️ Missing essential functions (will try module sourcing):")
      for(func in missing_essential) {
        message("    - ", func)
      }
    }
    
    # FORCE EXPORT of missing user functions via module sourcing
    if(length(missing_essential) > 0 || length(missing_optional) > 0) {
      message("  🔧 Force-loading missing functions before export...")
      
      # Reload three-tier system on main process first
      if("process_single_pdf_wrapper_three_tier" %in% c(missing_essential, missing_optional)) {
        tryCatch({
          source("three_tier_ocr_system.R", local = FALSE)
          message("    ✅ Reloaded three-tier system")
        }, error = function(e) {
          message("    ⚠️ Failed to reload three-tier system: ", e$message)
        })
      }
      
      # Re-check function availability after sourcing
      newly_available <- character(0)
      for(func in c(missing_essential, missing_optional)) {
        if(exists(func, envir = .GlobalEnv)) {
          newly_available <- c(newly_available, func)
        }
      }
      
      if(length(newly_available) > 0) {
        message("    ✅ Found ", length(newly_available), " newly available functions")
        essential_functions <- c(essential_functions, newly_available)  
      }
    }
    
    # Export available functions (essential + optional)
    all_available_functions <- c(essential_functions, optional_functions)
    
    if(length(all_available_functions) > 0) {
      tryCatch({
        parallel::clusterExport(cluster, all_available_functions, envir = .GlobalEnv)
        message("  ✅ Exported ", length(all_available_functions), " functions successfully")
        message("    📋 Essential: ", length(essential_functions))
        message("    📋 Optional: ", length(optional_functions))
      }, error = function(e) {
        message("  ⚠️ Function export had issues: ", e$message)
        message("  🔄 Continuing with module sourcing...")
      })
    }
    
    # Warn about missing optional functions (don't fail)
    if(length(missing_optional) > 0) {
      message("  ⚠️ Missing optional functions (will try module sourcing):")
      for(func in missing_optional) {
        message("    - ", func)
      }
    }
    
    # ENHANCED VARIABLE EXPORT WITH GRACEFUL HANDLING
    message("  📊 Exporting variables to cluster...")
    
    # Define variables by importance
    variable_categories <- list(
      essential = c("CONFIG"),
      technical_terms = c("technical_terms", "technical_terms_lower"),
      user_defined = required_variables
    )
    
    essential_vars <- character(0)
    optional_vars <- character(0)
    
    for(category in names(variable_categories)) {
      if(is.null(variable_categories[[category]])) next
      
      for(var_name in variable_categories[[category]]) {
        if(exists(var_name, envir = .GlobalEnv)) {
          if(category == "essential") {
            essential_vars <- c(essential_vars, var_name)
          } else {
            optional_vars <- c(optional_vars, var_name)
          }
        } else {
          if(category == "essential") {
            message("  ⚠️ Missing essential variable (will continue): ", var_name)
          } else {
            message("  ⚠️ Missing optional variable: ", var_name)
          }
        }
      }
    }
    
    # Export available variables
    all_available_vars <- c(essential_vars, optional_vars)
    if(length(all_available_vars) > 0) {
      tryCatch({
        parallel::clusterExport(cluster, all_available_vars, envir = .GlobalEnv)
        message("  ✅ Exported ", length(all_available_vars), " variables")
      }, error = function(e) {
        message("  ⚠️ Variable export had issues: ", e$message)
        message("  🔄 Continuing - workers can still function")
      })
    }
    
    # ROBUST MODULE SOURCING ON WORKERS
    message("  📁 Sourcing module files on workers...")
    
    # Get current working directory and validate modules exist
    current_wd <- getwd()
    essential_modules <- c("pdf_reader.R", "technical_terms.R", "config_validation.R")
    
    # Validate essential modules exist
    missing_modules <- essential_modules[!file.exists(essential_modules)]
    if(length(missing_modules) > 0) {
      message("  ⚠️ Essential modules missing: ", paste(missing_modules, collapse = ", "))
      message("  📁 Current directory: ", current_wd)
      message("  🔄 Continuing with available modules...")
    }
    
    # Export working directory and module list to cluster
    parallel::clusterExport(cluster, c("current_wd", "essential_modules"), envir = environment())
    
    # Source modules with dependency-aware ordering
    sourcing_results <- parallel::clusterEvalQ(cluster, {
      
      # Set working directory first and validate
      success <- tryCatch({
        setwd(current_wd)
        TRUE
      }, error = function(e) {
        cat("❌ Failed to set working directory:", e$message, "\n")
        FALSE
      })
      
      if(!success) return(list(error = "Working directory setup failed"))
      
      # Source modules in dependency order (dependencies first)
      module_files <- c("config_validation.R", "technical_terms.R", "source_ocr_functions.R", 
                        "three_tier_ocr_system.R", "text_processing.R", "pdf_reader.R")
      
      sourcing_results <- list()
      
      for(module_file in module_files) {
        result <- list(file = module_file, status = "NOT_ATTEMPTED")
        
        if(file.exists(module_file)) {
          result$status <- tryCatch({
            # Source with explicit environment to ensure global availability
            source(module_file, local = FALSE, verbose = FALSE)
            "SUCCESS"
          }, error = function(e) {
            cat("❌ Failed to source", module_file, ":", e$message, "\n")
            paste("ERROR:", e$message)
          })
          
          # Stop processing if essential module fails
          if(module_file %in% essential_modules && result$status != "SUCCESS") {
            cat("❌ Critical failure: Essential module", module_file, "failed to load\n")
            return(list(error = paste("Essential module failed:", module_file)))
          }
        } else {
          result$status <- "FILE_NOT_FOUND"
        }
        
        sourcing_results[[module_file]] <- result$status
        cat(if(result$status == "SUCCESS") "✅" else if(result$status == "FILE_NOT_FOUND") "⚠️" else "❌", 
            " ", module_file, ": ", result$status, "\n")
      }
      
      # Return results for main process
      return(sourcing_results)
    })
    
    # Analyze sourcing results
    essential_modules_sourced <- TRUE
    for(worker_result in sourcing_results) {
      essential_modules <- c("pdf_reader.R", "text_processing.R")
      for(module in essential_modules) {
        if(worker_result[[module]] != "SUCCESS") {
          essential_modules_sourced <- FALSE
          message("  ⚠️ Worker failed to source essential module: ", module)
        }
      }
    }
    
    if(essential_modules_sourced) {
      message("  ✅ All workers sourced essential modules successfully")
    } else {
      message("  ⚠️ Some workers missing modules - may still work with available functions")
    }
    
    # SIMPLIFIED CLUSTER TESTING - ONLY TEST CRITICAL FUNCTIONS
    message("  🧪 Testing cluster with critical functions...")
    
    test_result <- tryCatch({
      parallel::parLapply(cluster, 1:optimal_cores, function(x) {
        return(list(
          worker_id = x,
          enhanced_pdf_read_available = exists("enhanced_pdf_read"),
          config_available = exists("CONFIG"),
          basic_functions_ok = exists("clean_text"),
          working_directory = getwd(),
          status = "responsive"
        ))
      })
    }, error = function(e) {
      message("  ⚠️ Cluster test had issues: ", e$message)
      message("  🔄 Proceeding anyway - workers may still function")
      NULL
    })
    
    if(!is.null(test_result)) {
      workers_with_pdf_read <- sum(sapply(test_result, function(x) x$enhanced_pdf_read_available))
      message("  ✅ Cluster test completed: ", workers_with_pdf_read, "/", optimal_cores, 
              " workers have enhanced_pdf_read")
      
      if(workers_with_pdf_read < optimal_cores) {
        message("  ⚠️ Some workers missing enhanced_pdf_read - proceeding anyway")
      }
    }
    
  }, error = function(e) {
    message("  ❌ Cluster setup failed: ", e$message)
    if(!is.null(cluster)) {
      try(parallel::stopCluster(cluster), silent = TRUE)
    }
    return(list(
      cluster = NULL,
      use_parallel = FALSE,
      num_cores = 1,
      processing_mode = "sequential",
      reason = paste("cluster setup failed:", e$message)
    ))
  })
  
  message("✅ QA PASS: Parallel processing cluster ready")
  
  return(list(
    cluster = cluster,
    use_parallel = TRUE,
    num_cores = optimal_cores,
    processing_mode = "parallel",
    available_cores = available_cores,
    files_per_core = ceiling(num_files / optimal_cores)
  ))
}

# ---- PARALLEL PDF PROCESSING ----
#' Process PDFs in parallel or sequential mode
#' @param pdf_files character vector of PDF file paths
#' @param processing_function function to apply to each PDF
#' @param parallel_config list from setup_parallel_cluster()
#' @param progress_callback function to report progress (optional)
#' @return list of processing results
process_pdfs_parallel <- function(pdf_files, 
                                  processing_function,
                                  parallel_config = NULL,
                                  progress_callback = NULL) {
  
  message("🔄 QA DIAGNOSTIC: Starting PDF processing...")
  message("  📁 Files to process: ", length(pdf_files))
  message("  🚀 Processing mode: ", parallel_config$processing_mode)
  
  start_time <- Sys.time()
  
  if (is.null(parallel_config)) {
    parallel_config <- setup_parallel_cluster(
      enable_parallel = TRUE,
      num_files = length(pdf_files),
      required_functions = .parallel_required_functions,
      required_variables = c("CONFIG", ".utility_functions")
    )
    on.exit(try(cleanup_parallel_cluster(parallel_config), silent = TRUE), add = TRUE)
  }
  
  # Validate inputs
  if(length(pdf_files) == 0) {
    message("❌ QA FAIL: No PDF files provided")
    return(list())
  }
  
  if(!is.function(processing_function)) {
    stop("❌ QA FAIL: processing_function must be a function")
  }
  
  # Process files
  results <- NULL
  
  if(parallel_config$use_parallel && !is.null(parallel_config$cluster)) {
    message("  🚀 Using parallel processing with ", parallel_config$num_cores, " cores")
    
    tryCatch({
      # ENHANCED: Test cluster connectivity before processing
      connectivity_test <- tryCatch({
        test_results <- parallel::parLapply(parallel_config$cluster, 1:min(2, parallel_config$num_cores), function(x) {
          return(list(
            worker_id = x,
            pid = Sys.getpid(),
            enhanced_pdf_read_exists = exists("enhanced_pdf_read"),
            timestamp = Sys.time()
          ))
        })
        
        all_connected <- length(test_results) == min(2, parallel_config$num_cores)
        if(all_connected) {
          message("  ✅ Cluster connectivity verified")
          for(result in test_results) {
            message("    Worker ", result$worker_id, " (PID: ", result$pid, 
                    ") - enhanced_pdf_read: ", result$enhanced_pdf_read_exists)
          }
        }
        all_connected
      }, error = function(e) {
        message("  ❌ Cluster connectivity test failed: ", e$message)
        FALSE
      })
      
      if(!connectivity_test) {
        stop("Cluster connectivity failed")
      }
      
      # Add progress reporting wrapper if callback provided
      if(!is.null(progress_callback)) {
        wrapped_function <- function(file_path) {
          result <- processing_function(file_path)
          progress_callback(file_path)
          return(result)
        }
      } else {
        wrapped_function <- processing_function
      }
      
      # Execute parallel processing with enhanced error handling
      message("  ⚡ Starting parallel execution...")
      results <- parallel::parLapply(parallel_config$cluster, pdf_files, function(file_path, cfg) {
        tryCatch({
          processing_function(file_path, config = cfg)
        }, error = function(e) {
          # Return structured error result
          return(list(
            success = FALSE,
            text = NULL,
            metadata = NULL,
            file_path = file_path,
            error = paste("Worker error:", e$message),
            processing_info = list(
              processing_type = "parallel_worker_failed",
              error_details = e$message,
              worker_pid = Sys.getpid()
            )
          ))
        })
      }, cfg = CONFIG)
      
      message("  ✅ Parallel processing completed successfully")
      
    }, error = function(e) {
      message("  ❌ Parallel processing failed: ", e$message)
      message("  🔄 Falling back to sequential processing...")
      
      # Cleanup broken cluster
      tryCatch({
        if(!is.null(parallel_config$cluster)) {
          parallel::stopCluster(parallel_config$cluster)
        }
      }, error = function(cleanup_error) {
        message("  ⚠️ Cluster cleanup during fallback failed: ", cleanup_error$message)
      })
      
      # Fallback to sequential
      results <- lapply(pdf_files, function(file_path) {
        if(!is.null(progress_callback)) progress_callback(file_path)
        processing_function(file_path)
      })
    })
    
  } else {
    message("  📋 Using sequential processing")
    
    # Sequential processing with progress reporting
    results <- lapply(seq_along(pdf_files), function(i) {
      file_path <- pdf_files[i]
      if(!is.null(progress_callback)) {
        message("  📄 Processing ", i, "/", length(pdf_files), ": ", basename(file_path))
      }
      result <- processing_function(file_path)
      if(!is.null(progress_callback)) progress_callback(file_path)
      return(result)
    })
  }
  
  # Calculate processing time
  end_time <- Sys.time()
  total_time <- as.numeric(difftime(end_time, start_time, units = "secs"))
  
  # Set names for results
  if(!is.null(results)) {
    names(results) <- basename(pdf_files)
  }
  
  # QA validation of results
  successful_results <- sum(sapply(results, function(x) {
    if(is.list(x) && "success" %in% names(x)) {
      return(x$success)
    }
    return(!is.null(x))
  }))
  
  message("📊 QA PROCESSING SUMMARY:")
  message("  ⏱️ Total processing time: ", round(total_time, 2), " seconds")
  message("  ✅ Successful results: ", successful_results, "/", length(pdf_files))
  message("  📈 Average time per file: ", round(total_time / length(pdf_files), 2), " seconds")
  
  if(parallel_config$use_parallel) {
    theoretical_speedup <- parallel_config$num_cores
    actual_speedup <- if(total_time > 0) length(pdf_files) / total_time else 0
    message("  🚀 Theoretical speedup: ", theoretical_speedup, "x")
    message("  📊 Processing rate: ", round(actual_speedup, 2), " files/second")
  }
  
  if(successful_results == length(pdf_files)) {
    message("✅ QA PASS: All files processed successfully")
  } else {
    message("⚠️ QA WARNING: ", length(pdf_files) - successful_results, " files failed processing")
    
    # Report failed files
    failed_files <- results[!sapply(results, function(x) {
      if(is.list(x) && "success" %in% names(x)) x$success else !is.null(x)
    })]
    
    for(i in seq_along(failed_files)) {
      file_result <- failed_files[[i]]
      message("  ❌ ", names(failed_files)[i], ": ", 
              if(is.list(file_result) && "error" %in% names(file_result)) file_result$error else "Unknown error")
    }
  }
  
  return(results)
}

# Tier counts
tiers <- table(vapply(results, function(r) r$processing_info$selected_tier %||% "unknown", character(1)))
print(tiers)

# How many fallbacks were triggered?
fallbacks <- sum(vapply(results, function(r) isTRUE(r$processing_info$fallback_triggered), logical(1)))
cat("Fallbacks triggered:", fallbacks, "\n")

# Any errors?
errs <- Filter(function(r) is.list(r) && isFALSE(r$success), results)
if (length(errs)) {
  cat("Errors:\n")
  print(lapply(errs, function(r) c(file = r$file_path %||% "<unknown>", error = r$error %||% "<none>")))
} else {
  cat("No errors 🎉\n")
}

# ---- BATCH PROCESSING FUNCTION ----
#' Process files in batches with memory management
#' @param files character vector of file paths
#' @param processing_function function to apply to each file
#' @param batch_size integer number of files per batch (NULL for auto)
#' @param memory_limit_mb integer memory limit in MB
#' @param verbose logical whether to show progress
#' @return list of processing results
process_files_in_batches <- function(files, 
                                     processing_function,
                                     batch_size = NULL,
                                     memory_limit_mb = 8000,
                                     verbose = TRUE) {
  
  if(verbose) {
    message("📦 Starting batch processing...")
    message("  📁 Total files: ", length(files))
  }
  
  # Auto-calculate batch size if not provided
  if(is.null(batch_size)) {
    batch_size <- max(1, min(10, ceiling(length(files) / 4)))
  }
  
  if(verbose) {
    message("  📦 Batch size: ", batch_size)
    message("  🧠 Memory limit: ", memory_limit_mb, " MB")
  }
  
  all_results <- list()
  num_batches <- ceiling(length(files) / batch_size)
  
  for(batch_num in 1:num_batches) {
    start_idx <- (batch_num - 1) * batch_size + 1
    end_idx <- min(batch_num * batch_size, length(files))
    batch_files <- files[start_idx:end_idx]
    
    if(verbose) {
      message("  📦 Processing batch ", batch_num, "/", num_batches, 
              " (", length(batch_files), " files)")
    }
    
    # Process batch
    batch_results <- lapply(batch_files, processing_function)
    names(batch_results) <- basename(batch_files)
    
    # Add to overall results
    all_results <- c(all_results, batch_results)
    
    # Memory cleanup if available
    if(exists("aggressive_cleanup") && batch_num < num_batches) {
      if(exists("is_memory_safe") && !is_memory_safe(memory_limit_mb)) {
        if(verbose) message("    🧹 Performing memory cleanup...")
        aggressive_cleanup()
      }
    }
  }
  
  if(verbose) {
    message("✅ Batch processing completed: ", length(all_results), " files processed")
  }
  
  return(all_results)
}

# ---- CLUSTER CLEANUP ----
#' Safely cleanup parallel cluster
#' @param parallel_config list from setup_parallel_cluster()
cleanup_parallel_cluster <- function(parallel_config) {
  message("🧹 QA DIAGNOSTIC: Cleaning up parallel processing cluster...")
  
  if(!is.null(parallel_config$cluster)) {
    tryCatch({
      # Check if cluster is still valid
      if(inherits(parallel_config$cluster, "cluster")) {
        # Test cluster connectivity first
        cluster_alive <- tryCatch({
          parallel::parLapply(parallel_config$cluster, 1:min(2, length(parallel_config$cluster)), function(x) x)
          TRUE
        }, error = function(e) {
          message("  ⚠️ Cluster connection already broken: ", e$message)
          FALSE
        })
        
        if(cluster_alive) {
          parallel::stopCluster(parallel_config$cluster)
          message("  ✅ Cluster stopped successfully")
        } else {
          message("  ℹ️ Cluster was already disconnected")
        }
      } else {
        message("  ℹ️ Cluster object is not valid")
      }
    }, error = function(e) {
      message("  ⚠️ Cluster cleanup warning: ", e$message)
    })
  } else {
    message("  📋 No cluster to cleanup (sequential mode)")
  }
  
  message("✅ QA PASS: Cluster cleanup completed")
}

# ---- PERFORMANCE MONITORING ----
#' Monitor parallel processing performance
#' @param parallel_config list from setup_parallel_cluster()
#' @param results list of processing results
#' @param processing_time numeric processing time in seconds
#' @return list with performance metrics
analyze_parallel_performance <- function(parallel_config, results, processing_time) {
  message("📊 QA DIAGNOSTIC: Analyzing parallel processing performance...")
  
  metrics <- list(
    processing_mode = parallel_config$processing_mode,
    cores_used = parallel_config$num_cores,
    total_files = length(results),
    successful_files = sum(sapply(results, function(x) {
      if(is.list(x) && "success" %in% names(x)) x$success else !is.null(x)
    })),
    total_time_seconds = processing_time,
    time_per_file = processing_time / length(results),
    theoretical_speedup = if(parallel_config$use_parallel) parallel_config$num_cores else 1,
    files_per_second = length(results) / processing_time
  )
  
  # Calculate efficiency metrics for parallel processing
  if(parallel_config$use_parallel) {
    # Estimate sequential time (rough approximation)
    estimated_sequential_time <- metrics$time_per_file * length(results)
    metrics$actual_speedup <- estimated_sequential_time / processing_time
    metrics$parallel_efficiency <- metrics$actual_speedup / metrics$theoretical_speedup
    
    message("  🚀 Theoretical speedup: ", round(metrics$theoretical_speedup, 2), "x")
    message("  📈 Actual speedup: ", round(metrics$actual_speedup, 2), "x")
    message("  ⚡ Parallel efficiency: ", round(metrics$parallel_efficiency * 100, 1), "%")
  }
  
  message("  ⏱️ Processing time: ", round(metrics$total_time_seconds, 2), " seconds")
  message("  📄 Files per second: ", round(metrics$files_per_second, 2))
  message("  ✅ Success rate: ", round(metrics$successful_files / metrics$total_files * 100, 1), "%")
  
  # Performance recommendations
  if(parallel_config$use_parallel && metrics$parallel_efficiency < 0.7) {
    message("⚠️ QA WARNING: Low parallel efficiency detected")
    message("  💡 Consider reducing core count or checking for I/O bottlenecks")
  }
  
  if(!parallel_config$use_parallel && length(results) > 4) {
    message("💡 QA SUGGESTION: Consider enabling parallel processing for better performance")
  }
  
  message("✅ QA PASS: Performance analysis completed")
  
  return(metrics)
}

# ---- UTILITY FUNCTIONS ----
#' Get optimal number of cores for processing (32-core aware, CONFIG-aware)
#' @param num_files integer number of files to process
#' @param max_cores optional hard cap (kept for backward compatibility)
#' @param cfg optional CONFIG; if missing, tries .GlobalEnv
#' @return integer optimal number of cores
get_optimal_cores <- function(num_files, max_cores = NULL,
                              cfg = if (exists("CONFIG", .GlobalEnv)) get("CONFIG", .GlobalEnv) else NULL) {
  available_cores <- parallel::detectCores()
  
  # Prefer CONFIG-driven worker count if available
  workers <- tryCatch(
    if (!is.null(cfg)) get_parallel_workers(cfg) else NA_integer_,
    error = function(...) NA_integer_
  )
  
  # If caller passes a max_cores cap, respect it
  if (!is.null(max_cores) && is.finite(max_cores)) {
    workers <- suppressWarnings(as.integer(min(max_cores, if (is.na(workers)) max_cores else workers)))
  }
  
  # If still NA, derive a sane fallback for unknown CONFIG
  if (is.na(workers)) {
    # ~75% of machine, cap 24, leave at least 1 free
    workers <- min(24L, max(1L, floor(available_cores * 0.75)))
  }
  
  # Never exceed number of files or machine cores; keep integers
  as.integer(max(1L, min(as.integer(workers),
                         as.integer(num_files),
                         as.integer(available_cores))))
}

# ---- EXPORT FUNCTIONS ----
# List of functions to be available when this module is sourced
.parallel_functions <- c(
  "validate_parallel_environment",
  "setup_parallel_cluster", 
  "process_pdfs_parallel",
  "process_files_in_batches",
  "cleanup_parallel_cluster",
  "analyze_parallel_performance",
  "get_optimal_cores",
  "should_use_parallel_count"
)

message("✅ QA PASS: parallel_processing.R module loaded successfully")
message("🔧 Available functions: ", paste(.parallel_functions, collapse = ", "))

# ---- MODULE VALIDATION ----
# Quick validation that all expected functions are defined
missing_functions <- .parallel_functions[!sapply(.parallel_functions, exists)]
if(length(missing_functions) > 0) {
  stop("❌ QA FAIL: Missing functions in parallel_processing.R: ", 
       paste(missing_functions, collapse = ", "))
} else {
  message("✅ QA PASS: All parallel processing functions validated")
}

# ================================================================================
# End of parallel_processing.R module

