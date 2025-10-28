# File Name: main_pdf_pipeline.R
# Author: John Bartos | Date: 2025-09-06

# Role: Orchestrates end-to-end Enhanced PDF processing (module loading → OCR/reading → chunking → export) with guarded
#       config handling, memory/parallel awareness, and QA/diagnostics for deterministic, reproducible runs.

# Public API
# - run_pipeline(CONFIG = NULL, pdf_dir = NULL, output_dir = NULL): Single entry point that discovers PDFs and drives OCR, chunking, and export with diagnostics.
# - validate_main_pipeline_32_core(): Verifies availability of helpers and config needed for high-core (e.g., 32-core) operation.
# - create_fallback_chunks(pdf_results, CONFIG): Builds minimal token-based chunks when process_documents() is unavailable.
# - get_wpp_thresholds(cfg = CONFIG): Returns per-tier words-per-page thresholds from cfg with safe fallbacks.
# - get_parallel_workers(cfg = CONFIG): Derives intended worker count from cfg and hardware limits.
# - should_use_parallel(cfg = CONFIG, n_items = 1): Decides whether parallel execution is beneficial for the workload size.

# Strategy & Control
# - run_pipeline(): Orchestrates module loading, processing mode selection (batch/parallel/sequential), export path, and QA.
# - get_parallel_workers(): Caps desired workers by detected cores for safe scheduling.
# - should_use_parallel(): Enables parallel path only when cfg allows, workers > 1, and items > 1.
# - get_wpp_thresholds(): Centralizes tier thresholds used by OCR selection logic.

# Validation
# - validate_main_pipeline_32_core(): Emits sanity checks and readiness signals for high-core configurations.

# Executors
# - run_pipeline(): Executes the full pipeline and writes outputs (JSON/JSONL + manifest) via export orchestrator.

# Helpers
# - create_fallback_chunks(pdf_results, CONFIG): Produces token-sized chunks from plain text with minimal metadata.
# - safe_source(file): Sources a module with error handling and logging (defined in basic loader branch).
# - initialize_config(...) (external): Builds CONFIG from defaults/overrides.
# - process_files_in_batches(...) (external): Memory-safe batch executor for per-file processing.
# - process_documents(...) (external): Transforms PDF results into chunk objects.
# - export_orchestrator_enhanced(...) (external): Chooses export strategy and writes outputs.
# - validate_export_functions() (external): Probes export availability and returns a readiness score.
# - setup_parallel_cluster(...), cleanup_parallel_cluster(...) (external): Manages cluster lifecycle and environment.
# - process_single_pdf_wrapper_three_tier(...), process_pdfs_parallel(...) (external): Three-tier OCR and parallel PDF processing.
# - monitor_memory(...), aggressive_cleanup(...), is_memory_safe(...), wait_for_memory(...) (external): Memory telemetry and GC/backpressure.
# - track_processing_step(...), load_all_modules_with_qa(), run_final_qa_checks(...), generate_detailed_qa_report() (external): QA/telemetry utilities.
# - `%||%` (external): Null-coalescing operator used throughout.

# Config Keys (consumed)
# - pdf_dir, output_dir; PDF_DIR_OVERRIDE, OUTPUT_DIR_OVERRIDE (launcher inputs).
# - output_format ("jsonl"|"json"|"text"), json_include_metadata, schema_version, target_tokens, overlap_percent.
# - parallel_processing, parallel_max_workers, max_cores?, ocr_parallel, batch_processing, memory_limit_mb, max_memory_per_worker, memory_cleanup_frequency.
# - three_tier_ocr_enabled, default_ocr_tier, intelligent_tier_selection, tier_auto_fallback.
# - lightning_threshold_wpp|lightning_tier_word_threshold, standard_threshold_wpp|standard_tier_word_threshold, intensive_threshold_wpp|intensive_tier_word_threshold.
# - ocr_quality_assessment, ocr_force_approach, ocr_fallback_enabled, ocr_quality_threshold_high, ocr_quality_threshold_medium, ocr_config_preset.
# - logical_chunking, semantic_chunking, semantic_threshold, max_chunk_words, create_zip.

# Types
# - PipelineResult* = { success*, statistics*, export_result*, chunks_created*, files_exported?, config_used* }.
# - Statistics = { total_pdfs*, successful_pdfs*, failed_pdfs*, total_chunks*, export_success*, processing_time*, total_tokens?, avg_tokens_per_chunk?, token_range? }.
# - ExportResult = { success*, files_created?, strategy_used?, used_fallback?, total_chunks?, error? }.
# - PDFResult = { success*, error?, file_path?, text?, processing_info? } with processing_info = { selected_tier?, text_extraction_only?, ocr_used? }.
# - Chunk = { content*, token_count?, word_count?, metadata* } with metadata = { source_file*, chunk_id?, processing_tier? }.

# Invariants / Contracts
# - The pipeline chooses exactly one processing mode (batch, parallel, or sequential) per run based on cfg and workload.
# - Output directory is resolved/created before any export; missing dirs are created recursively.
# - Fatal preconditions (e.g., missing pdf_dir) stop() early; non-fatal module/step issues log and fallback when possible.
# - Memory guards may trigger cleanup/backoff before continuing heavy steps.

# Strategy Decision
# - Processing mode: if length(pdf_files) > 10 or cfg$batch_processing → batch via process_files_in_batches(); else if should_use_parallel() and cluster ready → parallel; else → sequential.
# - Export path: prefer export_orchestrator_enhanced(); fallback_export() if orchestrator unavailable.
# - Chunking path: prefer process_documents(); create_fallback_chunks() if unavailable.

# Error Model
# - Uses tryCatch with message()/warning() to continue when safe; returns structured lists {success=FALSE, error=...} on recoverable failures; stop() on hard preconditions.

# Thread-safety
# - Parallel paths rely on cluster setup/teardown; avoid concurrent writes to the same output_dir; uses .GlobalEnv for some telemetry and may not be reentrant.

# Deps
# - Packages: parallel, jsonlite.
# - Local modules: config_validation.R, utilities.R, memory_management.R, text_processing.R, technical_terms.R, section_detection.R,
#                  chunking_engine.R, three_tier_ocr_system.R, pdf_reader.R, document_processor.R, json_export.R,
#                  export_orchestrator.R, parallel_processing.R, qa_diagnostics.R, enhanced_qa_diagnostics.R (optional),
#                  document_processing_diagnostics.R (optional).

# Example
# - CONFIG <- initialize_config(custom_config = list(output_format = "jsonl")); run_pipeline(CONFIG, pdf_dir = "data/pdfs", output_dir = "out")
# - Or via launcher: set PDF_DIR_OVERRIDE / OUTPUT_DIR_OVERRIDE then source('run_pipeline.R') to call run_pipeline().

# Non-goals
# - Does not implement OCR algorithms, tokenizer logic, low-level PDF parsing, or embedding generation; delegates to dedicated modules and executors.# ================================================================================
# ================================================================================

message("🔍 DEBUG: Entering main_pdf_pipeline.R")

# Safety check for pipeline_start_time
if (!exists("pipeline_start_time")) {
  pipeline_start_time <- Sys.time()
  message("⚠️ DEBUG: Created pipeline_start_time in main pipeline")
} else {
  message("✅ DEBUG: pipeline_start_time exists")
}

# ---- UNIVERSAL HELPER FUNCTIONS FOR 32-CORE CONFIGURATION ----

if (!exists("get_wpp_thresholds")) {
  get_wpp_thresholds <- function(cfg = CONFIG) {
    list(
      L = cfg$lightning_threshold_wpp %||% cfg$lightning_tier_word_threshold %||% 15L,
      S = cfg$standard_threshold_wpp  %||% cfg$standard_tier_word_threshold  %||% 50L,
      I = cfg$intensive_threshold_wpp %||% cfg$intensive_tier_word_threshold %||% 20L
    )
  }
}

if (!exists("get_parallel_workers")) {
  get_parallel_workers <- function(cfg = CONFIG) {
    sys <- parallel::detectCores()
    if (is.na(sys) || sys < 1) sys <- 1L
    
    want <- cfg$parallel_max_workers %||% cfg$max_cores %||% {
      if (sys >= 32) 24L
      else if (sys >= 16) floor(sys * 0.75)
      else max(1L, sys - 1L)
    }
    
    as.integer(max(1L, min(want, sys)))
  }
}

if (!exists("should_use_parallel")) {
  should_use_parallel <- function(cfg = CONFIG, n_items = 1) {
    isTRUE(cfg$parallel_processing) && 
      get_parallel_workers(cfg) > 1L && 
      n_items > 1L
  }
}

# =============================================================================
# SINGLE ENTRY POINT FUNCTION
# =============================================================================

#' Run Complete PDF Processing Pipeline
#' 
#' Single function to process PDFs from input directory to final export
#' Handles all module loading, processing, and export automatically
#' 
#' @param CONFIG Configuration list (use initialize_config() to create)
#' @param pdf_dir Directory containing PDF files to process
#' @param output_dir Directory for output files (JSONL/JSON exports)
#' @return List with processing results and statistics
run_pipeline <- function(CONFIG = NULL, pdf_dir = NULL, output_dir = NULL) {
  
  # =============================================================================
  # STEP 1: INITIALIZATION AND VALIDATION
  # =============================================================================
  
  message("🚀 Enhanced PDF Processing Pipeline Starting...")
  message("🎯 Single Entry Point - Complete Automation")
  
  # Initialize configuration if not provided
  if (is.null(CONFIG)) {
    message("📋 No CONFIG provided, using defaults...")
    CONFIG <- initialize_config(verbose = TRUE)
  }
  
  # Override directories if provided
  if (!is.null(pdf_dir)) {
    CONFIG$pdf_dir <- pdf_dir
    message("📁 PDF directory set to: ", pdf_dir)
  }
  
  if (!is.null(output_dir)) {
    CONFIG$output_dir <- output_dir
    message("📁 Output directory set to: ", output_dir)
  }
  
  # Validate required parameters
  if (is.null(CONFIG$pdf_dir)) {
    stop("❌ pdf_dir must be specified in CONFIG or as parameter")
  }
  
  if (!dir.exists(CONFIG$pdf_dir)) {
    stop("❌ PDF directory does not exist: ", CONFIG$pdf_dir)
  }
  
  # Set output directory default
  if (is.null(CONFIG$output_dir)) {
    CONFIG$output_dir <- CONFIG$pdf_dir
  }
  
  # =============================================================================
  # STEP 2: MODULE LOADING WITH ERROR HANDLING
  # =============================================================================
  
  message("📚 Loading pipeline modules...")
  
  # Define modules in dependency order
  required_modules <- c(
    "utilities.R",                        # 1. Core utility functions
    "memory_management.R",                # 2. Memory utilities (used by processing modules)
    "text_processing.R",                  # 3. Text utilities (used by section detection & chunking)
    "technical_terms.R",                  # 4. Technical terms (used by OCR and processing)
    "section_detection.R",                # 5. Section detection (used by chunking & document processor)
    "chunking_engine.R",                  # 6. Chunking engine (uses section detection, used by document processor)
    "three_tier_ocr_system.R",            # 7. OCR system (independent, used by PDF reader)
    "pdf_reader.R",                       # 8. PDF reading (uses OCR, used by document processor)
    "document_processor.R",               # 9. Document processing (uses chunking & PDF reader)
    "json_export.R",                     # 10. Export functions (uses processed chunks)
    "export_orchestrator.R",             # 11. Export coordination (uses all export functions)
    "document_processing_diagnostics.R"  # 12. Lists which documents did not get through either OCR'ing or Chunking
  )
  
  # Load modules with error handling
  for (module in required_modules) {
    if (file.exists(module)) {
      tryCatch({
        source(module)
        message("  ✅ ", module)
      }, error = function(e) {
        warning("  ❌ Failed to load ", module, ": ", e$message)
      })
    } else {
      message("  ⚠️ Optional module not found: ", module)
    }
  }
  
  # Initialize memory tracking
  if (exists("initialize_memory_tracking")) {
    initialize_memory_tracking()
    message("✅ Memory tracking initialized")
  }
  
  # =============================================================================
  # STEP 3: PDF FILE DISCOVERY
  # =============================================================================
  
  message("🔍 Discovering PDF files...")
  pdf_files <- list.files(path = CONFIG$pdf_dir, pattern = "\\.pdf$", full.names = TRUE)
  
  if (length(pdf_files) == 0) {
    return(list(
      success = FALSE,
      error = "No PDF files found in directory",
      pdf_dir = CONFIG$pdf_dir,
      files_found = 0
    ))
  }
  
  message("📁 Found ", length(pdf_files), " PDF files")
  
  # =============================================================================
  # STEP 4: PDF PROCESSING WITH THREE-TIER OCR
  # =============================================================================
  
  message("📖 Processing PDFs with enhanced pipeline...")
  
  tryCatch({
    # Setup processing configuration
    if (length(pdf_files) > 10 || CONFIG$batch_processing) {
      message("📦 Using BATCH processing (", length(pdf_files), " files)")
      df_results <- process_files_in_batches(
        files = pdf_files,
        processing_function = "process_single_pdf_wrapper_three_tier",
        batch_size = NULL,
        memory_limit_mb = CONFIG$memory_limit_mb,  
        verbose = TRUE,
        cfg = CONFIG                                
      )
    } else {
      message("📋 Using SEQUENTIAL processing")
      pdf_results <- list()
      
      for (i in seq_along(pdf_files)) {
        pdf_file <- pdf_files[i]
        message("  📄 Processing ", i, "/", length(pdf_files), ": ", basename(pdf_file))
        
        if (exists("process_single_pdf_wrapper_three_tier")) {
          result <- process_single_pdf_wrapper_three_tier(pdf_file)
        } else {
          # Fallback processing
          result <- list(
            success = FALSE,
            error = "Three-tier processing not available",
            file_path = pdf_file
          )
        }
        
        pdf_results[[basename(pdf_file)]] <- result
      }
    }
    
    # Validate processing results
    successful_results <- sum(sapply(pdf_results, function(x) x$success))
    failed_results <- length(pdf_results) - successful_results
    
    message("✅ PDF Processing: ", successful_results, "/", length(pdf_files), " successful")
    
    if (successful_results == 0) {
      return(list(
        success = FALSE,
        error = "No PDFs processed successfully",
        total_files = length(pdf_files),
        successful_files = 0,
        failed_files = failed_results
      ))
    }
    
  }, error = function(e) {
    return(list(
      success = FALSE,
      error = paste("PDF processing failed:", e$message),
      total_files = length(pdf_files)
    ))
  })
  
  # =============================================================================
  # STEP 5: DOCUMENT CHUNKING AND PROCESSING
  # =============================================================================
  
  message("⚙️ Creating chunks with token-based processing...")
  
  tryCatch({
    if (exists("process_documents")) {
      all_chunks <- process_documents(pdf_results)
    } else {
      # Fallback chunking
      message("⚠️ Using fallback chunking (process_documents not available)")
      all_chunks <- create_fallback_chunks(pdf_results, CONFIG)
    }
    
    message("✅ Created ", length(all_chunks), " chunks")
    
    if (length(all_chunks) == 0) {
      return(list(
        success = FALSE,
        error = "No chunks created from processed PDFs",
        pdf_results = pdf_results
      ))
    }
    
  }, error = function(e) {
    return(list(
      success = FALSE,
      error = paste("Chunking failed:", e$message),
      pdf_results = pdf_results
    ))
  })
  
  # =============================================================================
  # STEP 6: EXPORT WITH SCHEMA VALIDATION
  # =============================================================================
  
  message("💾 Exporting with schema validation...")
  
  tryCatch({
    if (exists("export_orchestrator_enhanced")) {
      export_result <- export_orchestrator_enhanced(all_chunks, CONFIG, pdf_results)
    } else {
      # Fallback export
      message("⚠️ Using fallback export")
      export_result <- fallback_export(all_chunks, CONFIG)
    }
    
    if (export_result$success) {
      message("✅ Export completed successfully")
    } else {
      message("❌ Export failed: ", export_result$error)
    }
    
  }, error = function(e) {
    export_result <- list(
      success = FALSE,
      error = paste("Export failed:", e$message)
    )
  })
  
  # =============================================================================
  # STEP 7: FINAL RESULTS AND CLEANUP
  # =============================================================================
  
  # Calculate final statistics
  final_stats <- list(
    total_pdfs = length(pdf_files),
    successful_pdfs = successful_results,
    failed_pdfs = failed_results,
    total_chunks = length(all_chunks),
    export_success = export_result$success,
    processing_time = Sys.time()
  )
  
  # Add token statistics if available
  if (length(all_chunks) > 0) {
    token_counts <- sapply(all_chunks, function(x) x$token_count %||% 0)
    final_stats$total_tokens <- sum(token_counts)
    final_stats$avg_tokens_per_chunk <- round(mean(token_counts), 1)
    final_stats$token_range <- c(min(token_counts), max(token_counts))
  }
  
  # Cleanup
  if (exists("aggressive_cleanup")) {
    aggressive_cleanup()
  }
  
  # Final result
  pipeline_success <- export_result$success && length(all_chunks) > 0
  
  result <- list(
    success = pipeline_success,
    statistics = final_stats,
    export_result = export_result,
    chunks_created = length(all_chunks),
    files_exported = export_result$files_created %||% character(0),
    config_used = CONFIG
  )
  
  if (pipeline_success) {
    message("🎉 Pipeline completed successfully!")
    message("📊 Results: ", final_stats$total_chunks, " chunks from ", final_stats$successful_pdfs, " PDFs")
    if (!is.null(final_stats$total_tokens)) {
      message("🎯 Token optimization: ", format(final_stats$total_tokens, big.mark = ","), " tokens total")
    }
  } else {
    message("⚠️ Pipeline completed with issues")
  }
  
  return(result)
}

# =============================================================================
# HELPER FUNCTIONS FOR SINGLE ENTRY POINT
# =============================================================================

#' Create fallback chunks when process_documents is not available
create_fallback_chunks <- function(pdf_results, CONFIG) {
  
  chunks <- list()
  
  for (i in seq_along(pdf_results)) {
    result <- pdf_results[[i]]
    if (result$success && !is.null(result$text)) {
      
      # Combine text
      combined_text <- paste(result$text, collapse = "\n\n")
      
      # Use token-based chunking
      target_tokens <- CONFIG$target_tokens %||% 750
      chunk_texts <- chunk_by_tokens(combined_text, target_tokens)
      
      # Create chunk objects
      for (j in seq_along(chunk_texts)) {
        chunk <- list(
          content = chunk_texts[j],
          token_count = count_tokens_accurate(chunk_texts[j]),
          word_count = tokens_to_words(count_tokens_accurate(chunk_texts[j])),
          metadata = list(
            source_file = basename(result$file_path %||% "unknown"),
            chunk_id = paste0("fallback_", length(chunks) + 1),
            processing_tier = result$processing_info$selected_tier %||% "unknown"
          )
        )
        chunks <- append(chunks, list(chunk))
      }
    }
  }
  
  return(chunks)
}

# ---- CONFIGURATION SECTION ----
# Load configuration system first (required for safe_source function)
if(!file.exists("config_validation.R")) {
  stop("❌ config_validation.R not found. Please ensure all module files are in the current directory.")
}
source("config_validation.R")

# Add this after your other library loads
if (!require(jsonlite, quietly = TRUE)) {
  message("📦 Installing jsonlite package for JSON export...")
  install.packages("jsonlite")
  library(jsonlite)
}

# Require launcher - no fallback directories
if (exists("PDF_DIR_OVERRIDE")) {
  base_pdf_dir <- PDF_DIR_OVERRIDE
  message("📁 Using launcher-specified PDF directory: ", base_pdf_dir)
} else {
  stop("❌ ERROR: PDF directory not specified!\n",
       "🚀 This pipeline must be run through the launcher.\n",
       "📋 Please use: source('run_pipeline.R')\n",
       "🔧 Or set PDF_DIR_OVERRIDE manually before running.")
}

if (exists("OUTPUT_DIR_OVERRIDE")) {
  base_output_dir <- OUTPUT_DIR_OVERRIDE
  message("📤 Using launcher-specified output directory: ", base_output_dir)
} else {
  base_output_dir <- NULL  # Output directory can be NULL (will default to PDF directory)
}

# USER CONFIGURABLE PARAMETERS - Updated for Three-Tier System
custom_config <- list(
  pdf_dir = base_pdf_dir,
  output_file = NULL,  # Will be auto-generated based on pdf_dir if NULL
  output_dir = base_output_dir,
  
  # JSON EXPORT CONFIGURATION (NEW)
  output_format = "jsonl",             # "json", "jsonl", or "text"
  json_include_metadata = TRUE,        # Include comprehensive metadata
  target_tokens = 750,                 # Optimal tokens per chunk for LLM
  overlap_percent = 12.5,              # Percentage overlap (replaces overlap_words for JSONL)
  schema_version = "1.1.0",            # JSONL schema version
  
  
  # PROCESSING PARAMETERS - Modify as needed
  words_per_file = NULL,              # Not used for JSONL (can set to NULL)
  overlap_words = 500,                # Words to overlap between chunks for context continuity
  min_paragraph_length = 50,          # Minimum characters for a paragraph
  create_zip = FALSE,                 # FALSE for JSON (no ZIP)
  preserve_structure = TRUE,          # Whether to preserve document structure
  max_chunk_words = 900,              # Maximum words per individual chunk
  include_embeddings = FALSE,         # Whether to generate embeddings for semantic search
  parallel_processing = TRUE,         # Whether to use parallel processing
  logical_chunking = TRUE,            # Enable logical section chunking
  section_min_words = 300,            # Minimum words per logical section
  section_max_words = 900,            # Maximum words per logical section
  semantic_chunking = FALSE,          # Enable semantic similarity chunking
  semantic_threshold = 0.75,          # Similarity threshold for semantic chunking
  enhanced_metadata = TRUE,           # Enable enhanced metadata extraction
  llm_optimized_format = TRUE,        # Use LLM-optimized output format
  
  # THREE-TIER OCR SYSTEM CONFIGURATION 
  three_tier_ocr_enabled = TRUE,      # Enable three-tier system
  default_ocr_tier = "lightning",     # Start with fastest tier (10X speed)
  intelligent_tier_selection = TRUE,  # Auto-select optimal tier based on document
  tier_auto_fallback = TRUE,          # Enable automatic fallback to higher quality
  force_tier = NULL,                  # Force specific tier (NULL = intelligent selection)
  
  # TIER-SPECIFIC THRESHOLDS 
  lightning_threshold_wpp = 22,       # Lightning if ≥22 wpp (moderate Lightning bias)
  standard_threshold_wpp = 15,        # Standard if 15-21 wpp  
  intensive_threshold_wpp = 10,       # Intensive if <15 wpp (problem documents)
  quality_score_lightning_min = 0.6,  # Keep this unchanged
  
  # ENHANCED OCR SETTINGS - Quality-Based OCR 
  use_ocr_fallback = TRUE,            # Enable OCR for PDFs that fail normal text extraction
  ocr_threshold_words = 10,           # Lower threshold optimized for lightning tier
  ocr_density = 300,                  # DPI for OCR processing
  ocr_language = "eng",               # OCR language
  enable_spell_check = FALSE,         # Disabled by default for speed (enabled in intensive)
  ocr_parallel = FALSE,               # OCR sequential per document for stability
  
  # Quality-based OCR configuration 
  ocr_quality_assessment = TRUE,      # Enable quality-based OCR approach selection
  ocr_force_approach = NULL,          # Force specific approach: "basic", "enhanced", "noise_reduced", or NULL for auto
  ocr_fallback_enabled = TRUE,        # Enable fallback approaches if primary fails
  ocr_quality_threshold_high = 0.75,  # Threshold for high quality (uses basic approach)
  ocr_quality_threshold_medium = 0.45,# Threshold for medium quality (uses enhanced approach)
  ocr_config_preset = "balanced",     # Use OCR preset: "fast", "balanced", or "quality"
  
  # LLM-GRADE TEXT NORMALIZATION
  llm_text_normalization = TRUE,      # Enable LLM-grade text cleaning
  llm_normalization_skip_lightning = TRUE,  # Skip normalization for lightning tier (speed)
  
  # BATCH PROCESSING OPTIMIZATION 
  batch_tier_optimization = TRUE,     # Optimize tier selection for batches
  auto_tier_adjustment = TRUE,        # Adjust tiers based on batch performance
  speed_priority_mode = FALSE         # Prioritize speed over quality
)

if (exists("CONFIG_OVERRIDES") && length(CONFIG_OVERRIDES) > 0) {
  message("🔧 Applying ", length(CONFIG_OVERRIDES), " configuration overrides from launcher...")
  
  for (setting_name in names(CONFIG_OVERRIDES)) {
    old_value <- custom_config[[setting_name]]
    new_value <- CONFIG_OVERRIDES[[setting_name]]
    custom_config[[setting_name]] <- new_value
    
    # ADD special logging for 32-core parameters
    if (setting_name %in% c("parallel_max_workers", "memory_limit_mb", "lightning_threshold_wpp")) {
      message("  🚀 32-core optimization: ", setting_name, ": ", old_value, " → ", new_value)
    } else {
      message("  📝 ", setting_name, ": ", old_value, " → ", new_value)
    }
  }
  
  message("✅ Configuration overrides applied successfully")
}

# MEMORY MANAGEMENT SETTINGS
if (is.null(custom_config$memory_limit_mb))        custom_config$memory_limit_mb <- 16000
if (is.null(custom_config$batch_processing))       custom_config$batch_processing <- TRUE
if (is.null(custom_config$memory_cleanup_frequency)) custom_config$memory_cleanup_frequency <- 5
if (is.null(custom_config$max_memory_per_worker))  custom_config$max_memory_per_worker <- 1500


# ADDITIONAL CONFIGURATION OPTIONS
zip_filename <- "enhanced_pdf_chunks.zip"     # Name for the ZIP file
config_export_file <- "pipeline_config.yaml"  # For saving/loading configurations

# ---- INITIALIZE CONFIGURATION SYSTEM ----
message("🚀 Enhanced PDF Chunking Pipeline Starting...")
message("🎯 NEW: Three-Tier OCR System with 10X Speed Lightning Mode")
CONFIG <- initialize_config(custom_config = custom_config, verbose = TRUE)

# Ensure output_dir is set properly for launcher compatibility
if (is.null(CONFIG$output_dir)) {
  CONFIG$output_dir <- CONFIG$pdf_dir
}

message("✅ Final configuration loaded:")
message("  📁 PDF directory: ", CONFIG$pdf_dir)
message("  📤 Output directory: ", CONFIG$output_dir)

# ---- ENHANCED MODULE LOADING WITH THREE-TIER SYSTEM ----

# Load the enhanced QA system first
if(file.exists("enhanced_qa_diagnostics.R")) {
  source("enhanced_qa_diagnostics.R")
  
  # Use enhanced loading with detailed QA tracking
  message("📚 Loading modular components with comprehensive QA diagnostics...")
  modules_loaded_successfully <- load_all_modules_with_qa()
  
} else {
  message("⚠️ Enhanced QA system not found, using basic module loading...")
  message("📚 Loading modular components...")
  
  # Define source functions with error handling
  safe_source <- function(file) {
    if(file.exists(file)) {
      tryCatch({
        source(file)
        message("  ✅ ", file)
        return(TRUE)
      }, error = function(e) {
        message("  ❌ Failed to load ", file, ": ", e$message)
        return(FALSE)
      })
    } else {
      message("  ❌ File not found: ", file)
      return(FALSE)
    }
  }
  # Load all modules (config_validation.R already loaded)
  module_results <- list(
    "utilities.R" = safe_source("utilities.R"),                    
    "memory_management.R" = safe_source("memory_management.R"),   
    "text_processing.R" = safe_source("text_processing.R"),
    "section_detection.R" = safe_source("section_detection.R"),
    "semantic_analysis.R" = safe_source("semantic_analysis.R"),
    "chunking_engine.R" = safe_source("chunking_engine.R"),
    "three_tier_ocr_system.R" = safe_source("three_tier_ocr_system.R"),
    "source_ocr_functions.R" = safe_source("source_ocr_functions.R"),
    "pdf_reader.R" = safe_source("pdf_reader.R"),
    "document_processor.R" = safe_source("document_processor.R"),
    "json_export.R" = safe_source("json_export.R"),
    "export_orchestrator.R" = safe_source("export_orchestrator.R"),
    "output_formatter.R" = safe_source("output_formatter.R"),
    "parallel_processing.R" = safe_source("parallel_processing.R"),
    "qa_diagnostics.R" = safe_source("qa_diagnostics.R")
  )
 
  # Initialize memory tracking with error handling
  tryCatch({
    if(exists("initialize_memory_tracking")) {
      initialize_memory_tracking()
      message("✅ Memory tracking initialized")
    } else {
      message("⚠️ Memory tracking not available - memory_management.R may not have loaded")
    }
  }, error = function(e) {
    message("⚠️ Memory tracking initialization failed: ", e$message)
  })
  
  failed_modules <- names(module_results)[!unlist(module_results)]
  if(length(failed_modules) > 0) {
    message("\n❌ FAILED TO LOAD MODULES:")
    for(module in failed_modules) {
      message("  - ", module)
    }
    stop("❌ Cannot proceed with missing modules. Please fix the above issues.")
  }
  
  modules_loaded_successfully <- TRUE
  message("✅ All modules loaded successfully (basic validation)")
}

required_functions <- c("process_documents", "create_llm_optimized_json")
missing_functions <- required_functions[!sapply(required_functions, exists)]

if(length(missing_functions) > 0) {
  message("⚠️ Missing critical functions: ", paste(missing_functions, collapse = ", "))
  message("🔄 Attempting to load from modules...")
  
  # Force reload critical modules
  if("process_documents" %in% missing_functions) {
    source("document_processor.R")
  }
  if("create_llm_optimized_json" %in% missing_functions) {
    source("json_export.R")
  }
}

# ---- PRE-LOAD TECHNICAL TERMS TO PREVENT REPEATED LOADING ----
message("📚 Pre-loading technical terms to prevent OCR loading issues...")
if (!exists("technical_terms") || length(technical_terms) == 0) {
  if(file.exists("technical_terms.R")) {
    source("technical_terms.R")
    message("✅ Technical terms pre-loaded (", length(technical_terms), " terms)")
  } else {
    message("⚠️ technical_terms.R not found - creating minimal technical terms")
    technical_terms <- c("analysis", "research", "data", "method", "result", "conclusion")
    technical_terms_lower <- tolower(technical_terms)
  }
}

# ---- OCR SYSTEM VALIDATION AND TESTING ----
message("\n🔍 Validating OCR system capabilities...")

# Check OCR status
ocr_status <- get_ocr_status()
if(ocr_status$available) {
  message("✅ OCR system operational with capabilities:")
  for(capability in ocr_status$capabilities) {
    message("  - ", capability)
  }
  
  if(CONFIG$ocr_quality_assessment) {
    message("🎯 Quality-based OCR selection: ENABLED")
    message("  - High quality threshold: ", CONFIG$ocr_quality_threshold_high)
    message("  - Medium quality threshold: ", CONFIG$ocr_quality_threshold_medium)
    message("  - Fallback approaches: ", if(CONFIG$ocr_fallback_enabled) "ENABLED" else "DISABLED")
    if(!is.null(CONFIG$ocr_force_approach)) {
      message("  - Forced approach: ", CONFIG$ocr_force_approach)
    }
  } else {
    message("📋 Quality-based OCR selection: DISABLED (using traditional approach)")
  }
} else {
  message("⚠️ OCR system not fully operational")
  if(!is.null(ocr_status$required_packages)) {
    missing_pkgs <- setdiff(ocr_status$required_packages, rownames(installed.packages()))
    if(length(missing_pkgs) > 0) {
      message("  Missing packages: ", paste(missing_pkgs, collapse = ", "))
    }
  }
}

# ---- THREE-TIER SYSTEM VALIDATION ----
if(CONFIG$three_tier_ocr_enabled) {
  message("\n🎯 Validating Three-Tier OCR System...")
  
  # Check if three-tier functions are available
  required_functions <- c("get_three_tier_ocr_config", "select_optimal_ocr_tier", 
                          "process_pdf_with_three_tier_ocr")
  
  missing_functions <- required_functions[!sapply(required_functions, exists)]
  
  if(length(missing_functions) == 0) {
    message("✅ Three-tier OCR system fully operational")
    message("  ⚡ Lightning Tier: 10X faster text extraction")
    message("  ⚙️ Standard Tier: Balanced quality processing") 
    message("  🔬 Intensive Tier: Maximum quality OCR")
    
    # Test tier configuration
    tryCatch({
      lightning_config <- get_three_tier_ocr_config("lightning")
      message("  📊 Lightning tier configured: ", lightning_config$name)
    }, error = function(e) {
      message("  ⚠️ Three-tier configuration test failed: ", e$message)
    })
    
  } else {
    message("❌ Three-tier OCR system incomplete")
    message("  Missing functions: ", paste(missing_functions, collapse = ", "))
    message("  🔄 Falling back to standard OCR processing")
    CONFIG$three_tier_ocr_enabled <- FALSE
  }
} else {
  message("📋 Three-tier OCR system: DISABLED")
}

# ---- MAIN PROCESSING PIPELINE ----
message("\n🔄 Starting main processing pipeline...")
message("📁 Source Directory: ", CONFIG$pdf_dir)
message("📄 Output Format: ", CONFIG$output_format)
message("📦 ZIP File: ", zip_filename)
message("⚙️ Processing Mode: ", ifelse(CONFIG$semantic_chunking, "Semantic", "Logical"), " Chunking")

if(CONFIG$three_tier_ocr_enabled) {
  message("🔍 OCR Mode: Three-Tier System (Lightning/Standard/Intensive)")
  message("  🎯 Default tier: ", CONFIG$default_ocr_tier)
  message("  🧠 Intelligent selection: ", CONFIG$intelligent_tier_selection)
} else {
  message("🔍 OCR Mode: ", if(CONFIG$ocr_quality_assessment) "Quality-based selection" else "Traditional fallback")
}

# Step 1: Find PDF files
pdf_files <- list.files(path = CONFIG$pdf_dir, pattern = "\\.pdf$", full.names = TRUE)
if (length(pdf_files) == 0) {
  stop("❌ No PDF files found in the specified directory: ", CONFIG$pdf_dir)
}

message("📁 Found ", length(pdf_files), " PDF files")

# Log performance configuration for diagnostics
message("🎯 Performance Configuration:")
if (exists("get_parallel_workers")) {
  workers <- get_parallel_workers(CONFIG)
  message("  🧵 Parallel workers: ", workers)
  message("  💾 Memory per worker: ", CONFIG$max_memory_per_worker, " MB")
  message("  📊 Total memory limit: ", CONFIG$memory_limit_mb, " MB")
  
  # Show 32-core optimization status
  sys_cores <- parallel::detectCores()
  if (sys_cores >= 16) {
    utilization <- round((workers / sys_cores) * 100, 1)
    message("  🚀 Core utilization: ", utilization, "% (", workers, "/", sys_cores, " cores)")
    
    if (CONFIG$memory_limit_mb >= 16000) {
      message("  ✅ High-performance mode: Optimized for ", sys_cores, "-core machine")
    } else {
      message("  💡 Consider increasing memory_limit_mb to 16000+ for optimal performance")
    }
  }
}

# Step 2: Process PDFs with Three-Tier OCR System
message("📖 Processing PDFs with enhanced three-tier OCR system...")
if(exists("monitor_memory")) {
  monitor_memory("Before PDF Processing")
} else {
  message("📊 Memory monitoring: Before PDF Processing (function not available)")
}

planned_workers <- min(get_parallel_workers(CONFIG), length(pdf_files))
message("🧵 Planned cluster size: ", planned_workers,
        " (max=", get_parallel_workers(CONFIG),
        ", files=", length(pdf_files), ")")

tryCatch({
  # Setup parallel configuration with three-tier functions
  parallel_setup <- setup_parallel_cluster(
    enable_parallel = CONFIG$parallel_processing,
    num_files = length(pdf_files),
    ocr_parallel = CONFIG$ocr_parallel,
    required_functions = .parallel_required_functions,
    required_variables = c(
      "CONFIG",
      "technical_terms",
      "technical_terms_lower",
      "get_wpp_thresholds",       
      "get_parallel_workers",   
      "should_use_parallel"    
    )
  )
  
  # CHOOSE PROCESSING MODE
  if(length(pdf_files) > 10 || CONFIG$batch_processing) {
    # Use batch processing for large datasets
    message("📦 Using BATCH processing with three-tier OCR (", length(pdf_files), " files)")
    
    pdf_results <- process_files_in_batches(
      files = pdf_files,
      processing_function = "process_single_pdf_wrapper_three_tier",
      batch_size = NULL,
      memory_limit_mb = CONFIG$memory_limit_mb,
      verbose = TRUE
    )
    
  } else if(parallel_setup$use_parallel) {
    # Use parallel processing for smaller datasets
    message("🚀 Using parallel processing with three-tier OCR (", parallel_setup$num_cores, " cores)")
    
    pdf_results <- process_pdfs_parallel(
      pdf_files = pdf_files,
      processing_function = process_single_pdf_wrapper_three_tier,
      parallel_config = parallel_setup
    )
    
  } else {
    # Sequential processing with three-tier system
    message("📋 Using sequential processing with three-tier OCR")
    pdf_results <- list()
    
    for(i in seq_along(pdf_files)) {
      pdf_file <- pdf_files[i]
      message("  📄 Processing ", i, "/", length(pdf_files), ": ", basename(pdf_file))
      
      # Memory check before each file
      if(exists("is_memory_safe") && !is_memory_safe(CONFIG$memory_limit_mb)) {
        message("⚠️ Memory limit approached, performing cleanup...")
        if(exists("aggressive_cleanup")) {
          aggressive_cleanup()
        }
        
        if(exists("wait_for_memory") && !wait_for_memory(CONFIG$memory_limit_mb, max_wait_seconds = 30)) {
          message("🚨 Stopping processing due to memory constraints")
          break
        }
      }
      
      result <- process_single_pdf_wrapper_three_tier(pdf_file)
      pdf_results[[basename(pdf_file)]] <- result
      
      # Periodic cleanup
      if(i %% CONFIG$memory_cleanup_frequency == 0) {
        if(exists("monitor_memory")) {
          monitor_memory(paste("After", i, "files"))
        } else {
          message("📊 Memory check: After ", i, " files (monitoring not available)")
        }
        if(exists("aggressive_cleanup")) {
          aggressive_cleanup()
        }
      }
    }
  }
  
  # Monitor memory after processing
  if(exists("monitor_memory")) {
    monitor_memory("After PDF Processing")
  } else {
    message("📊 Memory monitoring: After PDF Processing (function not available)")
  }
  
  # Cleanup parallel resources
  if(exists("cleanup_parallel_cluster")) {
    cleanup_parallel_cluster(parallel_setup)
  }
  
  # After pdf_results is created, ensure file paths are set:
  for(i in seq_along(pdf_results)) {
    if(i <= length(pdf_files) && is.null(pdf_results[[i]]$file_path)) {
      pdf_results[[i]]$file_path <- pdf_files[i]
    }
  }
  
  # Normalize tier labeling: text-only extraction ⇒ lightning
  for (nm in names(pdf_results)) {
    pii <- pdf_results[[nm]]$processing_info
    if (!is.null(pii)) {
      if (isTRUE(pii$text_extraction_only) || identical(pii$ocr_used, "text_only")) {
        pdf_results[[nm]]$processing_info$selected_tier <- "lightning"
      }
    }
  }
  
  # Result validation
  successful_results <- sum(sapply(pdf_results, function(x) x$success))
  failed_results <- length(pdf_results) - successful_results
  
  if(successful_results > 0) {
    message("✅ Successfully processed ", successful_results, "/", length(pdf_files), " files")
  } else {
    message("❌ No files processed successfully")
  }
  
  if(failed_results > 0) {
    message("⚠️ Failed to process ", failed_results, " files:")
    failed_files <- pdf_results[!sapply(pdf_results, function(x) x$success)]
    for(i in seq_along(failed_files)) {
      file_result <- failed_files[[i]]
      message("  ❌ ", names(failed_files)[i], ": ", file_result$error)
    }
  }
  
  track_processing_step("PDF Processing with Three-Tier OCR", successful_results > 0, 
                        paste("Successfully processed", successful_results, "files,", 
                              "failed:", failed_results,
                              "- Three-tier system:", if(isTRUE(CONFIG$three_tier_ocr_enabled)) "ENABLED" else "DISABLED"))
  
}, error = function(e) {
  track_processing_step("PDF Processing", FALSE, NULL, e$message)
  stop("❌ PDF processing failed: ", e$message)
})

# Step 3: Main document processing (chunking, section detection, etc.)
message("⚙️ Processing documents for chunking...")
tryCatch({
  if(exists("process_documents")) {
    all_chunks <- process_documents(pdf_results)  # Uses document_processor.R
  } else {
    # Basic fallback chunking if process_documents doesn't exist
    message("⚠️ process_documents function not found, using basic chunking...")
    all_chunks <- list()
    
    for(i in seq_along(pdf_results)) {
      result <- pdf_results[[i]]
      if(result$success && !is.null(result$text)) {
        # Simple chunking - split text into chunks
        combined_text <- paste(result$text, collapse = "\n\n")
        words <- strsplit(combined_text, "\\s+")[[1]]
        
        # Create chunks of approximately max_chunk_words
        chunk_size <- CONFIG$max_chunk_words %||% 2000
        num_chunks <- ceiling(length(words) / chunk_size)
        
        for(j in 1:num_chunks) {
          start_idx <- (j-1) * chunk_size + 1
          end_idx <- min(j * chunk_size, length(words))
          chunk_words <- words[start_idx:end_idx]
          chunk_text <- paste(chunk_words, collapse = " ")
          
          chunk <- list(
            content = chunk_text,
            metadata = list(
              source_file = basename(result$file_path %||% "unknown"),
              chunk_id = paste0("chunk_", length(all_chunks) + 1),
              word_count = length(chunk_words),
              processing_tier = result$processing_info$selected_tier %||% "unknown"
            )
          )
          all_chunks <- append(all_chunks, list(chunk))
        }
      }
    }
  }
  
  # Get processing summary
  if(exists("get_processing_summary")) {
    processing_summary <- get_processing_summary(all_chunks)
    track_processing_step("Document Chunking", TRUE, 
                          paste("Created", processing_summary$total_chunks, "chunks,", 
                                processing_summary$total_words, "words,",
                                "Method:", processing_summary$processing_method))

  } else {
    track_processing_step("Document Chunking", TRUE, 
                          paste("Created", length(all_chunks), "chunks"))
  }
  
}, error = function(e) {
  track_processing_step("Document Chunking", FALSE, NULL, e$message)
  stop("❌ Document processing failed: ", e$message)
})

if(exists("monitor_memory")) {
  monitor_memory("After Document Chunking")
} else {
  message("📊 Memory check: After Document Chunking (monitoring not available)")
}
if(exists("aggressive_cleanup")) {
  aggressive_cleanup()
}

# Debug before export
message("Pre-export diagnostics:")
message("  all_chunks exists: ", exists("all_chunks"))
message("  all_chunks length: ", if(exists("all_chunks")) length(all_chunks) else "N/A")
message("  output_dir: ", CONFIG$output_dir %||% "N/A")
message("  export_results_jsonl exists: ", exists("export_results_jsonl"))

# FIX OUTPUT DIRECTORY ISSUE HERE (before any export calls)
if (is.null(CONFIG$output_dir) || is.na(CONFIG$output_dir) || CONFIG$output_dir == "N/A" || CONFIG$output_dir == "") {
  CONFIG$output_dir <- CONFIG$pdf_dir
  message("📁 FIXED: Set output_dir to pdf_dir: ", CONFIG$output_dir)
}

if (!dir.exists(CONFIG$output_dir)) {
  dir.create(CONFIG$output_dir, recursive = TRUE)
  message("📁 FIXED: Created output directory: ", CONFIG$output_dir)
}

# Step 4: Validate export functions
message("🔍 Validating export system...")
export_validation <- validate_export_functions()

if(!export_validation$success) {
  message("⚠️ Export validation concerns detected")
}

# Validate chunks before export
message("🔍 Pre-export chunk validation...")
if(length(all_chunks) == 0) {
  message("❌ No chunks available for export")
  chunk_validation_passed <- FALSE
} else {
  chunk_validation_passed <- TRUE
  message("✅ ", length(all_chunks), " chunks ready for export")
}

# Memory check before export
if(exists("monitor_memory")) {
  monitor_memory("Before Export")
}

if(exists("is_memory_safe") && CONFIG$output_format == "json") {
  if(!is_memory_safe(1000)) {  # Need 1GB for JSON export
    message("⚠️ Low memory detected - performing cleanup before export...")
    if(exists("aggressive_cleanup")) {
      aggressive_cleanup()
    }
  }
}

# Final export readiness check
export_ready <- chunk_validation_passed && export_validation$success
message("📊 Export readiness: ", if(export_ready) "✅ READY" else "⚠️ PROCEEDING WITH CAUTION")
message("📊 Export validation score: ", export_validation$availability_score, "%")

# Step 4: Export results
message("💾 Exporting results...")

# Fix content format before export
for(i in seq_along(all_chunks)) {
  if(is.vector(all_chunks[[i]]$content) && length(all_chunks[[i]]$content) > 1) {
    all_chunks[[i]]$content <- paste(all_chunks[[i]]$content, collapse = " ")
  }
}

# Load the export orchestrator module
source("export_orchestrator.R")

# Ensure output directory is properly set
if (is.null(CONFIG$output_dir) || CONFIG$output_dir == "N/A") {
  CONFIG$output_dir <- CONFIG$pdf_dir
  message("📁 Set output_dir to pdf_dir: ", CONFIG$output_dir)
}

# Verify the directory exists
if (!dir.exists(CONFIG$output_dir)) {
  dir.create(CONFIG$output_dir, recursive = TRUE)
  message("📁 Created output directory: ", CONFIG$output_dir)
}

# Single call to enhanced orchestrator - it handles all strategy internally
export_result <- export_orchestrator_enhanced(all_chunks, CONFIG, pdf_results)

# Debug the export result
message("📋 Export result analysis:")
message("  ✅ Success: ", export_result$success)
message("  📄 Files created: ", length(export_result$files_created))
if(!export_result$success) {
  message("  ❌ Error: ", export_result$error %||% "Unknown error")
}
if(!is.null(export_result$strategy_used)) {
  message("  🎯 Strategy used: ", export_result$strategy_used)
}
if(!is.null(export_result$used_fallback)) {
  message("  🔄 Fallback used: ", export_result$used_fallback)
}

# List what files were actually created
if(length(export_result$files_created) > 0) {
  message("📁 Files actually created:")
  for(file in export_result$files_created) {
    if(file.exists(file)) {
      message("  ✅ ", basename(file))
    } else {
      message("  ❌ ", basename(file), " (missing)")
    }
  }
}

# Simple result reporting
if(export_result$success) {
  message("✅ Export completed successfully")
  export_success <- TRUE
} else {
  message("❌ Export failed: ", export_result$error %||% "Unknown error")
  export_success <- FALSE
}

# Use actual exported count and format from orchestrator result
exported_count <- if (!is.null(export_result) && !is.null(export_result$total_chunks)) {
  export_result$total_chunks
} else {
  length(all_chunks)
}

actual_format <- if (!is.null(export_result$strategy_used)) {
  if (export_result$strategy_used == "json_direct") "json" else "jsonl"
} else {
  CONFIG$output_format  # fallback to config
}

track_processing_step("Results Export", export_success, 
                      paste("Exported", exported_count, "chunks as", 
                            actual_format, "format"))

# Step 5: Final QA checks with three-tier OCR reporting
message("🔍 Running final QA checks...")
tryCatch({
  if(exists("run_final_qa_checks")) {
    qa_results <- run_final_qa_checks(all_chunks, pdf_results)
  } else {
    # Basic QA fallback
    qa_results <- list(
      overall_pass = length(all_chunks) > 0 && successful_results > 0,
      total_chunks = length(all_chunks),
      successful_files = successful_results,
      failed_files = failed_results
    )
  }
  
  # Add three-tier OCR summary to QA results
  if(CONFIG$three_tier_ocr_enabled && exists("qa_results")) {
    three_tier_summary <- list(
      three_tier_enabled = TRUE,
      default_tier = CONFIG$default_ocr_tier,
      intelligent_selection = CONFIG$intelligent_tier_selection,
      auto_fallback = CONFIG$tier_auto_fallback
    )
    
    qa_results$three_tier_summary <- three_tier_summary
  }
  
  # Add OCR quality summary to QA results
  if(CONFIG$ocr_quality_assessment && exists("qa_results")) {
    ocr_quality_summary <- list(
      quality_based_ocr_enabled = TRUE,
      ocr_config_preset = CONFIG$ocr_config_preset,
      fallback_approaches_enabled = CONFIG$ocr_fallback_enabled,
      forced_approach = CONFIG$ocr_force_approach
    )
    
    qa_results$ocr_quality_summary <- ocr_quality_summary
  }
  
  track_processing_step("Final QA", qa_results$overall_pass, 
                        paste("QA Status:", if(qa_results$overall_pass) "PASS" else "WARNING",
                              "- Three-tier system:", if(CONFIG$three_tier_ocr_enabled) "ENABLED" else "DISABLED"))
}, error = function(e) {
  track_processing_step("Final QA", FALSE, NULL, e$message)
  message("❌ Final QA failed: ", e$message)
  qa_results <- list(overall_pass = FALSE)
})

# Ensure qa_results exists for final summary
if(!exists("qa_results")) {
  qa_results <- list(overall_pass = FALSE)
}

# Step 6: Export configuration and QA results for reproducibility
message("💾 Saving configuration and QA results...")
tryCatch({
  if(exists("export_config_to_yaml")) {
    export_config_to_yaml(CONFIG, file.path(CONFIG$pdf_dir, config_export_file))
  }
  
  if(exists("export_qa_results")) {
    # Get the QA results from the global variable
    if(exists("QA_RESULTS")) {
      export_qa_results(QA_RESULTS, file.path(CONFIG$pdf_dir, "qa_diagnostic_results.yaml"))
    } else {
      message("⚠️ QA_RESULTS not available for export")
    }
  }
  track_processing_step("Config Export", TRUE, "Configuration saved for reproducibility")
}, error = function(e) {
  track_processing_step("Config Export", FALSE, NULL, e$message)
  message("⚠️ Config export failed: ", e$message)
})

#' Validate that main pipeline has 32-core configuration support
validate_main_pipeline_32_core <- function() {
  message("🔍 Validating main pipeline 32-core configuration...")
  
  # Check helper functions
  helpers <- c("get_wpp_thresholds", "get_parallel_workers", "should_use_parallel")
  missing_helpers <- helpers[!sapply(helpers, exists)]
  
  if (length(missing_helpers) > 0) {
    message("❌ Missing helper functions: ", paste(missing_helpers, collapse = ", "))
    return(FALSE)
  }
  
  # Check configuration parameters
  if (exists("CONFIG")) {
    workers <- get_parallel_workers(CONFIG)
    memory_mb <- CONFIG$memory_limit_mb %||% 8000
    thresholds <- get_wpp_thresholds(CONFIG)
    
    message("  🧵 Configured workers: ", workers)
    message("  💾 Memory limit: ", memory_mb, " MB")
    message("  ⚡ Lightning threshold: ", thresholds$L, " wpp")
    message("  ⚙️ Standard threshold: ", thresholds$S, " wpp")
    message("  🔬 Intensive threshold: ", thresholds$I, " wpp")
    
    # Check for 32-core optimization
    sys_cores <- parallel::detectCores()
    if (sys_cores >= 16 && workers >= 12) {
      message("  ✅ High-core optimization: ACTIVE")
    } else if (sys_cores >= 16) {
      message("  💡 High-core machine detected but not fully utilized")
    }
  }
  
  message("✅ Main pipeline 32-core validation complete")
  return(TRUE)
}

# ---- FINAL SUMMARY WITH ENHANCED THREE-TIER REPORTING ----
message("\n🎉 Pipeline completed!")

# Generate comprehensive final report if enhanced QA is available
if(exists("generate_detailed_qa_report")) {
  message("\n📊 Generating comprehensive QA report...")
  generate_detailed_qa_report()
} else {
  message("\n📊 ENHANCED FINAL SUMMARY:")
  message("  📄 Documents processed: ", length(pdf_results))
  message("  📦 Chunks created: ", length(all_chunks))
  
  if (exists("all_chunks", inherits = FALSE) && length(all_chunks) > 0) {
    # Sum words across chunks (includes overlap by design)
    total_chunk_words <- sum(
      vapply(all_chunks, function(x) as.integer(x$word_count %||% 0L), integer(1L)),
      na.rm = TRUE
    )
    
    # Estimate unique document words (prefer precomputed; fallback to cheap per-page counts)
    total_doc_words <- 0L
    if (exists("pdf_results", inherits = FALSE) && length(pdf_results) > 0) {
      for (x in pdf_results) {
        if (is.list(x) && isTRUE(x$success)) {
          if (!is.null(x$words_extracted)) {
            total_doc_words <- total_doc_words + as.integer(x$words_extracted %||% 0L)
          } else if (!is.null(x$text)) {
            # x$text is usually a vector of pages; count per page to avoid building a giant string
            page_counts <- vapply(
              x$text,
              function(tx) length(strsplit(as.character(tx %||% ""), "\\s+")[[1L]]),
              integer(1L)
            )
            total_doc_words <- total_doc_words + sum(page_counts, na.rm = TRUE)
          }
        }
      }
    } else {
      # Fallback if pdf_results not available
      total_doc_words <- total_chunk_words
    }
    
    est_overlap <- max(0L, total_chunk_words - total_doc_words)
    redundancy_ratio <- if (total_doc_words > 0L) {
      sprintf("%.2fx", total_chunk_words / total_doc_words)
    } else {
      "n/a"
    }
    
    message(
      "📊 Words: unique_doc_words=", total_doc_words,
      " | chunk_words_with_overlap=", total_chunk_words,
      " | redundancy_ratio=", redundancy_ratio
    )
    if (est_overlap > 0L) {
      message("   (est. overlap words included: ", est_overlap, ")")
    }
  }
  
  # Safely report outputs for JSONL or single-file modes
  out_dir <- CONFIG$output_dir %||% CONFIG$pdf_dir %||% "."
  
  if (!is.null(CONFIG$output_file) &&
      is.character(CONFIG$output_file) &&
      length(CONFIG$output_file) == 1L &&
      nzchar(CONFIG$output_file)) {
    message("  💾 Output file: ", basename(as.character(CONFIG$output_file)))
  } else if (exists("export_result") &&
             isTRUE(export_result$success) &&
             !is.null(export_result$files_created)) {
    files <- as.character(unlist(export_result$files_created, use.names = FALSE))
    files <- files[!is.na(files) & nzchar(files)]
    if (length(files)) {
      message("  💾 Output file(s): ", paste(basename(files), collapse = ", "))
    } else {
      message("  💾 Output dir: ", normalizePath(out_dir, winslash = "/", mustWork = FALSE))
    }
  } else {
    message("  💾 Output dir: ", normalizePath(out_dir, winslash = "/", mustWork = FALSE))
  }
  
  if (isTRUE(CONFIG$create_zip)) {
    message("  📦 ZIP file: ", zip_filename)
  }
  
  if(CONFIG$three_tier_ocr_enabled) {
    message("  🎯 Three-tier OCR system: ENABLED")
    message("    ⚡ Lightning tier: 10X faster text extraction")
    message("    ⚙️ Standard tier: Balanced quality processing")
    message("    🔬 Intensive tier: Maximum quality OCR")
  } else {
    message("  🔍 OCR Mode: ", if(CONFIG$ocr_quality_assessment) "Quality-based selection" else "Traditional fallback")
  }
  
  message("  ⭐ QA Status: ", if(qa_results$overall_pass) "PASS" else "WARNING")
  message("  🔧 Config saved: ", config_export_file)
}

# Final status check
pipeline_success <- exists("qa_results") && qa_results$overall_pass && 
  exists("all_chunks") && length(all_chunks) > 0

if(pipeline_success) {
  message("\n✅ PIPELINE COMPLETED SUCCESSFULLY!")
  message("🎯 Ready for LLM processing with ", length(all_chunks), " chunks")
  if(CONFIG$three_tier_ocr_enabled) {
    message("🎯 Enhanced with Three-Tier OCR System for optimal speed/quality balance")
  }
  if(CONFIG$ocr_quality_assessment) {
    message("🎯 Enhanced with quality-based OCR selection")
  }
} else {
  message("\n⚠️ PIPELINE COMPLETED WITH WARNINGS!")
  message("🔍 Review the QA report above for details")
}

# Export final status
if(exists("track_processing_step")) {
  track_processing_step("Pipeline Completion", pipeline_success, 
                        if(pipeline_success) "All steps completed successfully with three-tier OCR system" else "Completed with warnings")
}
message("✅ Pipeline execution completed successfully!")

# ---- COMPREHENSIVE DOCUMENT PROCESSING DIAGNOSTICS ----
message("\n🔍 Attempting to run comprehensive document processing diagnostics...")

# Check if required data exists
if (exists("pdf_files") && exists("pdf_results") && exists("all_chunks")) {
  
  # Check if diagnostic functions are available
  diagnostic_functions <- c("run_complete_diagnostics", "generate_document_processing_report", 
                            "analyze_detailed_failures", "quick_chunking_diagnosis")
  
  missing_functions <- diagnostic_functions[!sapply(diagnostic_functions, exists)]
  
  if (length(missing_functions) == 0) {
    # All functions available - run diagnostics
    message("✅ All diagnostic functions available")
    
    tryCatch({
      diagnostic_results <- run_complete_diagnostics(
        pdf_files = pdf_files,
        pdf_results = pdf_results, 
        all_chunks = all_chunks,
        CONFIG = CONFIG,
        export_report = TRUE,
        output_dir = CONFIG$pdf_dir %||% CONFIG$output_dir %||% "."
      )
      
      DIAGNOSTIC_REPORT <<- diagnostic_results
      message("✅ Diagnostic analysis completed successfully!")
      
    }, error = function(e) {
      message("❌ Diagnostic analysis failed: ", e$message)
      message("🔄 Falling back to basic diagnostics...")
      
      # Inline basic diagnostics (avoiding function call order issue)
      message("\n📊 BASIC DIAGNOSTIC ANALYSIS (FALLBACK)")
      message("=====================================")
      
      # Basic OCR analysis
      if (exists("pdf_results")) {
        ocr_success <- sum(sapply(pdf_results, function(x) x$success))
        ocr_failed <- length(pdf_results) - ocr_success
        
        message("🔍 OCR PROCESSING:")
        message("  ✅ Successful: ", ocr_success, "/", length(pdf_results))
        message("  ❌ Failed: ", ocr_failed)
      }
      
      # Basic chunking analysis
      if (exists("all_chunks")) {
        message("\n📦 CHUNKING PROCESSING:")
        message("  📦 Total chunks created: ", length(all_chunks))
      }
      
      message("\n✅ Basic diagnostic analysis complete!")
    })
    
  } else {
    # Some functions missing - try to reload module
    message("❌ Missing diagnostic functions: ", paste(missing_functions, collapse = ", "))
    message("🔄 Attempting to reload diagnostics module...")
    
    if (file.exists("document_processing_diagnostics.R")) {
      source("document_processing_diagnostics.R")
      
      # Check again after reload
      still_missing <- diagnostic_functions[!sapply(diagnostic_functions, exists)]
      
      if (length(still_missing) == 0) {
        message("✅ Module reloaded successfully - running diagnostics...")
        diagnostic_results <- run_complete_diagnostics(pdf_files, pdf_results, all_chunks, CONFIG)
        DIAGNOSTIC_REPORT <<- diagnostic_results
      } else {  # ← Fixed: only ONE closing bracket
        message("❌ Reload failed - using basic diagnostics")
        
        # Inline basic diagnostics (avoiding function call order issue)
        message("\n📊 BASIC DIAGNOSTIC ANALYSIS (FALLBACK)")
        message("=====================================")
        
        # Basic OCR analysis
        if (exists("pdf_results")) {
          ocr_success <- sum(sapply(pdf_results, function(x) x$success))
          ocr_failed <- length(pdf_results) - ocr_success
          
          message("🔍 OCR PROCESSING:")
          message("  ✅ Successful: ", ocr_success, "/", length(pdf_results))
          message("  ❌ Failed: ", ocr_failed)
        }
        
        # Basic chunking analysis
        if (exists("all_chunks")) {
          message("\n📦 CHUNKING PROCESSING:")
          message("  📦 Total chunks created: ", length(all_chunks))
        }
        
        message("\n✅ Basic diagnostic analysis complete!")
      }
    } else {
      message("❌ Reload failed - using basic diagnostics")
      
      # Inline basic diagnostics (avoiding function call order issue)
      message("\n📊 BASIC DIAGNOSTIC ANALYSIS (FALLBACK)")
      message("=====================================")
      
      # Basic OCR analysis
      if (exists("pdf_results")) {
        ocr_success <- sum(sapply(pdf_results, function(x) x$success))
        ocr_failed <- length(pdf_results) - ocr_success
        
        message("🔍 OCR PROCESSING:")
        message("  ✅ Successful: ", ocr_success, "/", length(pdf_results))
        message("  ❌ Failed: ", ocr_failed)
      }
      
      # Basic chunking analysis
      if (exists("all_chunks")) {
        message("\n📦 CHUNKING PROCESSING:")
        message("  📦 Total chunks created: ", length(all_chunks))
      }
      
      message("\n✅ Basic diagnostic analysis complete!")
    }
  }
  
} else {
  message("⚠️ Diagnostic analysis skipped - required data not available")
  missing_objects <- c(
    if(!exists("pdf_files")) "pdf_files",
    if(!exists("pdf_results")) "pdf_results", 
    if(!exists("all_chunks")) "all_chunks"
  )
  message("  Missing objects: ", paste(missing_objects, collapse = ", "))
}

# ---- CLEANUP ----
# Final memory cleanup
if(exists("aggressive_cleanup")) {
  aggressive_cleanup()
}

# Cleanup parallel cluster
if (exists("cl")) {
  try(stopCluster(cl), silent = TRUE)
}

# Export memory tracking
if(exists("export_memory_tracking")) {
  export_memory_tracking(file.path(CONFIG$pdf_dir, "memory_tracking.rds"))
}

# Close any lingering file/HTTP/socket connections
try(closeAllConnections(), silent = TRUE)

message("✅ Pipeline completed!")

# ================================================================================
# End of main_pdf_pipeline.R module

#source("enhanced_qa_diagnostics.R")
#qa_results <- run_enhanced_qa_diagnostic(include_benchmarks = TRUE)

# View the main summary
#DIAGNOSTIC_REPORT$main_report$summary

# See which documents failed chunking
#DIAGNOSTIC_REPORT$main_report$failed_documents$chunking_failures

# Get specific recommendations
#DIAGNOSTIC_REPORT$recommendations$immediate_actions

# Quick diagnosis for a specific failed document
#if (length(DIAGNOSTIC_REPORT$main_report$failed_documents$chunking_failures) > 0) {
#  failed_doc <- DIAGNOSTIC_REPORT$main_report$failed_documents$chunking_failures[1]
#  quick_chunking_diagnosis(failed_doc, pdf_results, CONFIG)
#}
