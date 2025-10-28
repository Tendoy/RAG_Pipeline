# ================================================================================
# File Name: run_pipeline.R
# Author: John Bartos | Date: 2025-09-06

# source("run_pipeline.R")  # single-call launcher

# Role: External launcher for the PDF pipeline that sets source/output dirs and config overrides, preflights inputs, selects
#       core/memory strategy, exports *_OVERRIDE globals, sources main_pdf_pipeline.R, times execution, reports outcomes, and
#       lists created artifacts.

# Invariants / Contracts
# - pdf_directory and pipeline_location must exist; main_pdf_pipeline.R must exist in pipeline_location prior to launch.
# - At least one *.pdf must be present in pdf_directory or the run aborts.
# - Working directory is set to pipeline_location before sourcing and left unchanged afterward.
# - Globals exported: PDF_DIR_OVERRIDE (always), OUTPUT_DIR_OVERRIDE (when set), CONFIG_OVERRIDES (always).

# Strategy Decision
# - If detectCores() ≥ 16 ⇒ HIGH-PERFORMANCE MODE: parallel_max_workers = min(24, floor(0.75 * cores)), memory_limit_mb = 16–32 GB tiered.
# - Else ⇒ STANDARD MODE: parallel_max_workers = max(1, cores - 1), memory_limit_mb = 8000.
# - output_dir defaults to pdf_directory when output_directory is NULL; config_overrides merged into pipeline_config then published.

# Error Model
# - Preflight failures (missing dirs/files/no PDFs) stop() immediately with a clear message.
# - main_pdf_pipeline.R is sourced inside tryCatch; on error, detailed diagnostics are message()-logged and run ends with stop(call.=FALSE).
# - On success, execution time and optional DIAGNOSTIC_REPORT/export_result summaries are printed; missing optional artifacts are tolerated.

# Thread-safety
# - Not thread-safe or reentrant: clears workspace, changes working directory, and assigns globals in .GlobalEnv; uses no shared locks.

# Deps
# - R packages: parallel (detectCores).
# - Local modules: main_pdf_pipeline.R (sourced); optionally reads DIAGNOSTIC_REPORT and export_result produced by the pipeline.

# Example
# - pdf_directory <- "/path/to/pdfs"; pipeline_location <- "/path/to/pipeline"; output_directory <- NULL
# - source("run_pipeline.R")  # launches preflight→configure→execute→report

# Non-goals
# - Does not run OCR/chunking itself, manage clusters, mutate pipeline internals beyond *_OVERRIDE globals, or persist configs to YAML.
# ================================================================================

# Clear environment and reset
rm(list = ls())
if (interactive()) rm(list = ls())
graphics.off()
cat("\014")
options(stringsAsFactors = FALSE)
set.seed(123)
par(mfrow = c(1, 1))

# =============================================================================
# USER CONFIGURATION SECTION
# =============================================================================

message("🚀 PDF Processing Pipeline Launcher")
message("====================================")

# CONFIGURE YOUR DIRECTORIES HERE
pdf_directory <- "C:/Users/bartosj1/OneDrive - Jacobs Engineering Group Inc/Desktop/Libraries/Honeydew"
pipeline_location <- "C:/Users/bartosj1/OneDrive - Jacobs Engineering Group Inc/Desktop/Vector"

# OUTPUT CONFIGURATION (optional - will use pdf_directory if not specified)
output_directory <- NULL  # Set to specific path if you want outputs elsewhere, or leave NULL

# USER CONFIGURATION SECTION FOR 32-CORE OPTIMIZATION

# Detect system capabilities
system_cores <- parallel::detectCores()
message("🖥️ Detected ", system_cores, " cores on this system")

# Heuristics for a 32-core box
if (system_cores >= 16) {
  optimal_memory_mb <- if (system_cores >= 32) 32000 else if (system_cores >= 24) 24000 else 16000
  # Use up to 75% of cores, cap at 24 for stability
  max_cores_to_use <- min(24, floor(system_cores * 0.75))
  max_cores_to_use <- max(2, max_cores_to_use)
  message("🚀 HIGH-PERFORMANCE MODE:")
  message("  💾 Memory: ", optimal_memory_mb, " MB")
  message("  🎯 Cores: ", max_cores_to_use, " (", round((max_cores_to_use/system_cores)*100, 1), "% utilization)")
} else {
  optimal_memory_mb <- 8000
  max_cores_to_use <- max(1, system_cores - 1)
  message("📋 Standard mode for ", system_cores, " cores")
}

config_overrides <- list(
  # Memory (keep your working settings)
  memory_limit_mb = optimal_memory_mb,
  max_memory_per_worker = 1500,
  
  # Parallelism (keep working settings)
  parallel_processing = TRUE,
  batch_processing = TRUE,
  parallel_max_workers = max_cores_to_use,
  max_cores = max_cores_to_use,
  
  # THREE-TIER OCR (validated parameters from your logs)
  three_tier_ocr_enabled = TRUE,
  default_ocr_tier = "lightning",        # Keep successful setting
  intelligent_tier_selection = TRUE,
  tier_auto_fallback = TRUE,
  
  # TIER THRESHOLDS 
  lightning_threshold_wpp = 15,   # Very aggressive Lightning
  standard_threshold_wpp = 75,    # Standard for edge cases  
  intensive_threshold_wpp = 10,    # Intensive for worst cases       
  
  # CHUNKING (validated parameters - check logs for recognition)
  target_tokens = 750,                   # Keep working setting
  max_chunk_words = 900,                # STABILIZE: Prevent oversized chunks
  min_chunk_words = 300,                # STABILIZE: Reduce throwaway chunks
  overlap_percent = 12.5,               # Keep working setting
  logical_chunking = TRUE,              # KEEP semantic quality - only disable for rescue
  
  # OUTPUT (keep working settings)
  output_format = "jsonl",
  enhanced_metadata = TRUE,
  
  # PDF REPAIR (VERIFY these show "PDF Repair: ENABLED" in logs, not "ignored keys")
  pdf_repair_enabled = TRUE,
  pdf_repair_max_attempts = 6
  )

# Optional: print a brief expectation banner
if (system_cores >= 16) {
  message("\n🎯 EXPECTED PERFORMANCE GAINS:")
  message("  🚀 3–5× faster on large batches")
  message("  ⚡ Greater lightning-tier usage (fast path)")
  message("  📊 ", max_cores_to_use, " workers total")
  message("  💾 ", round(optimal_memory_mb/1024, 1), " GB memory ceiling\n")
}

# =============================================================================
# LAUNCHER EXECUTION


message("📁 Configured directories:")
message("  📄 PDF source: ", pdf_directory)
message("  🔧 Pipeline location: ", pipeline_location)
if (!is.null(output_directory)) {
  message("  📤 Output location: ", output_directory)
} else {
  message("  📤 Output location: Same as PDF source")
}

# Validate directories
if (!dir.exists(pdf_directory)) {
  stop("❌ ERROR: PDF directory does not exist: ", pdf_directory)
}

if (!dir.exists(pipeline_location)) {
  stop("❌ ERROR: Pipeline location does not exist: ", pipeline_location)
}

if (!file.exists(file.path(pipeline_location, "main_pdf_pipeline.R"))) {
  stop("❌ ERROR: main_pdf_pipeline.R not found in: ", pipeline_location)
}

# Set working directory to pipeline location
message("🔄 Setting working directory to pipeline location...")
setwd(pipeline_location)
message("✅ Working directory set to: ", getwd())

# Check for PDF files in source directory
pdf_files_found <- list.files(pdf_directory, pattern = "\\.pdf$", ignore.case = TRUE)
if (length(pdf_files_found) == 0) {
  stop("❌ ERROR: No PDF files found in directory: ", pdf_directory)
}

message("📋 Found ", length(pdf_files_found), " PDF files to process:")
for (i in seq_along(pdf_files_found)) {
  message("  ", i, ". ", pdf_files_found[i])
}

# =============================================================================
# PIPELINE CONFIGURATION SETUP
# =============================================================================

message("\n⚙️ Setting up pipeline configuration...")

# Create configuration overrides for the pipeline
pipeline_config <- list(
  pdf_dir = pdf_directory,
  output_dir = if (is.null(output_directory)) pdf_directory else output_directory
)

# Apply any user-specified config overrides
if (length(config_overrides) > 0) {
  pipeline_config <- c(pipeline_config, config_overrides)
  message("🔧 Applied ", length(config_overrides), " configuration overrides")
}

# Set global variables that the pipeline expects
PDF_DIR_OVERRIDE <<- pdf_directory
if (!is.null(output_directory)) {
  OUTPUT_DIR_OVERRIDE <<- output_directory
}
CONFIG_OVERRIDES <<- config_overrides

message("✅ Pipeline configuration ready")

# =============================================================================
# EXECUTE MAIN PIPELINE
# =============================================================================

message("\n🎯 Launching main PDF processing pipeline...")
message(paste(rep("=", 50), collapse = ""))

# Record start time BEFORE tryCatch
pipeline_start_time <- Sys.time()

tryCatch(
  {
    message("🔍 DEBUG: About to source main_pdf_pipeline.R")
    source("main_pdf_pipeline.R")
    
    # ---- success reporting only ----
    pipeline_end_time <- Sys.time()
    execution_time <- as.numeric(difftime(pipeline_end_time, pipeline_start_time, units = "mins"))
    
    message("\n", paste(rep("=", 50), collapse = ""))
    message("🎉 PIPELINE EXECUTION COMPLETED SUCCESSFULLY!")
    message("⏱️ Total execution time: ", round(execution_time, 2), " minutes")
    
    # Report final results if available
    if (exists("DIAGNOSTIC_REPORT")) {
      summary <- DIAGNOSTIC_REPORT$main_report$summary
      message("📊 Final Results:")
      message("  📁 Documents processed: ", summary$total_documents)
      message("  ✅ Successfully chunked: ", summary$chunking_successful)
      message("  📊 Success rate: ", summary$overall_success_rate, "%")
      if (!is.null(DIAGNOSTIC_REPORT$export_file)) {
        message("  📄 Detailed report: ", basename(DIAGNOSTIC_REPORT$export_file))
      }
    }
    
    # List output files if available
    tryCatch({
      if (exists("export_result") && !is.null(export_result$files_created)) {
        files <- as.character(unlist(export_result$files_created, use.names = FALSE))
        files <- files[!is.na(files) & nzchar(files)]
        if (length(files)) {
          message("📤 Output files created:")
          for (f in files) {
            ok <- tryCatch(file.exists(f), error = function(.e) FALSE)
            if (isTRUE(ok)) {
              sz <- tryCatch(round(file.size(f) / 1024, 1), error = function(.e) NA_real_)
              name <- tryCatch(basename(f), error = function(.e) as.character(f))
              msg_sz <- if (!is.na(sz)) paste0(" (", sz, " KB)") else ""
              message("  📄 ", name, msg_sz)
            } else {
              name <- tryCatch(basename(f), error = function(.e) as.character(f))
              message("  ❌ ", name, " (missing)")
            }
          }
        }
      }
    }, error = function(.e) {
      message("⚠️ Couldn’t list output files: ", conditionMessage(.e))
    })
  },
  error = function(err) {
    # ---- failure reporting only ----
    pipeline_end_time <- Sys.time()
    execution_time <- as.numeric(difftime(pipeline_end_time, pipeline_start_time, units = "mins"))
    
    message(paste0("\n", strrep("=", 50)))
    message("❌ PIPELINE EXECUTION FAILED!")
    message("⏱️ Execution time before failure: ", round(execution_time, 2), " minutes")
    message("🚨 Error details: ", conditionMessage(err))
    
    message("\n🔍 Debugging information:")
    message("  📁 Working directory: ", getwd())
    message("  📄 PDF directory: ", pdf_directory)
    message("  📋 PDF files found: ", length(pdf_files_found))
    if (exists("pdf_results")) {
      successful_ocr <- sum(vapply(pdf_results, function(x) isTRUE(x$success), logical(1)))
      message("  🔍 OCR results: ", successful_ocr, "/", length(pdf_results), " successful")
    }
    if (exists("all_chunks")) {
      message("  📦 Chunks created: ", length(all_chunks))
    }
    
    stop("Pipeline execution failed. See error details above.", call. = FALSE)
  }
)

# =============================================================================
# LAUNCHER COMPLETION
# =============================================================================

message("\n✅ PDF Processing Pipeline Launcher completed!")
message("🔄 Working directory remains: ", getwd())

if (exists("DIAGNOSTIC_REPORT") && !is.null(DIAGNOSTIC_REPORT$export_file)) {
  message("📋 For detailed analysis, review: ", DIAGNOSTIC_REPORT$export_file)
}

# Close any lingering connections opened during sourcing/IO
try(closeAllConnections(), silent = TRUE)

message("\n🎯 Pipeline launcher finished successfully!")

# ================================================================================
# End of run_pipeline.R module