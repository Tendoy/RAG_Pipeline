# File Name: memory_management.R
# Author: John Bartos | Date: 2025-09-06
# Role: Memory monitoring and cleanup guardrails for high-throughput PDF processing; provides live usage sampling, aggressive
#       GC/connection cleanup, per-PDF cleanup hooks, backpressure via wait_for_memory(), lightweight leak detection, and a
#       memory-safe batch executor with diagnostics.
# Public API
# - initialize_memory_tracking(): Starts a per-process MEMORY_TRACKING state and records an initial sample.
# - get_memory_usage(): Returns current R and estimated system memory usage with gc() details and a timestamp.
# - monitor_memory(label = "Memory Check", verbose = TRUE, return_info = FALSE): Samples memory, logs, and appends to tracking.
# - aggressive_cleanup(verbose = TRUE): Closes lingering connections, runs multiple GCs, purges common temp globals, and reports freed MB.
# - cleanup_after_pdf(pdf_result = NULL, verbose = FALSE): Strips heavy fields from a single PDF result and triggers aggressive_cleanup().
# - is_memory_safe(max_memory_mb = 4000, verbose = TRUE): Boolean guard that compares estimated system usage to a limit.
# - wait_for_memory(max_memory_mb = 4000, max_wait_seconds = 60, cleanup_interval = 10): Busy-waits with periodic cleanup until safe or timeout.
# - detect_memory_leaks(threshold_mb = 500): Fits a trend on recent samples and returns a leak flag with slope and recommendation.
# - calculate_batch_size(num_files, avg_file_size_mb = 150, memory_limit_mb = 4000, safety_factor = 0.5): Computes a bounded, safe batch size.
# - process_files_in_batches(files, processing_function, batch_size = NULL, memory_limit_mb = 4000, verbose = TRUE, cfg = CONFIG):
#   Executes files in memory-safe batches, applying processing_function and cleaning between items/batches.
# - export_memory_tracking(output_file = NULL): Summarizes/optionally persists tracking to RDS and returns a compact summary list.
# - print_memory_report(): Prints a current/peak usage report and tracking duration.
#
# Strategy & Control
# - wait_for_memory(): Orchestrates backpressure by alternating sleeps and aggressive_cleanup() until usage ≤ limit or timeout.
# - process_files_in_batches(): Drives batch sizing, pre-batch checks, per-file tryCatch execution, and between-step cleanups.
# - initialize_memory_tracking(): Establishes deterministic, per-process tracking state in .GlobalEnv and emits a first sample.
#
# Validation
# - is_memory_safe(): Enforces a single numeric threshold against estimated system usage and logs on violation.
# - detect_memory_leaks(): Validates stability by regressing recent r_memory samples and comparing slope to a normalized bound.
#
# Executors
# - aggressive_cleanup(): Performs side-effectful cleanup (connections/GC/global temps) to reclaim memory.
# - cleanup_after_pdf(): Performs targeted result shrinking followed by aggressive cleanup.
# - process_files_in_batches(): Executes the workload with bounded memory footprint and resilient error capture.
#
# Structure Builders
# - initialize_memory_tracking(): Builds MEMORY_TRACKING = {enabled, start_time, tracking_points, peak_*}.
# - export_memory_tracking(): Builds summary_data = {tracking_points, start_time, end_time, peak_*, duration_minutes} (and writes RDS when requested).
# - get_memory_usage(): Builds {r_memory_mb, system_memory_mb (conservative), gc_info, timestamp} with error fallback.
#
# Helpers
# - muffle_conn_warnings(expr): Local helper to silence “closing unused connection” warnings during GC passes.
# - processing_function (external): User-supplied function or function name invoked per file; may accept cfg.
#
# Types
# - MemoryUsage* = { r_memory_mb*, system_memory_mb*, gc_info?, timestamp*, error? }.
# - LeakReport* = { leak_detected*, trend_slope_mb?, recommendation?, reason? }.
# - TrackingSummary* = { tracking_points*, start_time*, end_time*, peak_r_memory*, peak_system_memory*, duration_minutes* }.
# - BatchResults = named list of per-file results; on error an entry is { success*, error*, file_path*, processing_info? }.
#
# Invariants / Contracts
# - calculate_batch_size(): Returns integer in [1, min(8, num_files)] based on floor(safety_factor * memory_limit / per-file cost).
# - wait_for_memory(): Returns within max_wait_seconds; TRUE iff usage became ≤ max_memory_mb.
# - process_files_in_batches(): Calls cleanup_after_pdf() after each file and aggressive_cleanup() after each batch.
#
# Strategy Decision
# - If batch_size is NULL ⇒ compute via calculate_batch_size(); else honor provided batch_size within loop bounds.
# - Before each batch: if wait_for_memory() is FALSE ⇒ emit message and stop further batching.
# - During batch: if is_memory_safe() becomes FALSE ⇒ trigger aggressive_cleanup() and continue.
#
# Error Model
# - Functions prefer tryCatch with logged message()s; getters return structured fallbacks (zeros + error message) on failure.
# - Per-file failures in process_files_in_batches() return a structured error entry; the overall run continues.
#
# Thread-safety
# - Uses .GlobalEnv$MEMORY_TRACKING; safe per R process; not synchronized across parallel workers or sessions.
#
# Deps
# - Base R (gc, connections, utils::saveRDS, Sys.time/Sys.sleep) and stats::lm for trend estimation; no external packages.
#
# Example
# - initialize_memory_tracking(); ok <- wait_for_memory(4000); results <- process_files_in_batches(files, "enhanced_pdf_read",
#   memory_limit_mb = 4000, cfg = CONFIG); summary <- export_memory_tracking("out/memory_tracking.rds")
#
# Non-goals
# - No OS-level memory reservation/limiting, inter-process coordination, GPU management, or cross-worker shared tracking.
# ================================================================================

#' Get current memory usage in MB
get_memory_usage <- function() {
  tryCatch({
    # Get R memory info
    gc_info <- gc(verbose = FALSE)
    r_memory_mb <- sum(gc_info[, "used"]) * 8 / 1024 / 1024  # Convert to MB
    
    # Get system memory (simplified)
    system_memory_mb <- r_memory_mb * 1.5  # Conservative estimate
    
    return(list(
      r_memory_mb = round(r_memory_mb, 1),
      system_memory_mb = round(system_memory_mb, 1),
      gc_info = gc_info,
      timestamp = format(Sys.time(), "%Y-%m-%d %H:%M:%S")
    ))
    
  }, error = function(e) {
    return(list(
      r_memory_mb = 0,
      system_memory_mb = 0,
      gc_info = NULL,
      timestamp = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
      error = e$message
    ))
  })
}

#' Monitor memory usage during processing
monitor_memory <- function(label = "Memory Check", verbose = TRUE, return_info = FALSE) {
  memory_info <- get_memory_usage()
  
  if(verbose) {
    message(sprintf("🧠 %s: R=%.1fMB, System=%.1fMB", 
                    label, memory_info$r_memory_mb, memory_info$system_memory_mb))
  }
  
  # Store in tracking if it exists
  if(exists("MEMORY_TRACKING", envir = .GlobalEnv)) {
    current_tracking <- get("MEMORY_TRACKING", envir = .GlobalEnv)
    current_tracking$tracking_points <- append(current_tracking$tracking_points, list(list(
      label = label,
      r_memory = memory_info$r_memory_mb,
      system_memory = memory_info$system_memory_mb,
      timestamp = memory_info$timestamp
    )))
    
    # Update peaks
    current_tracking$peak_r_memory <- max(current_tracking$peak_r_memory, memory_info$r_memory_mb)
    current_tracking$peak_system_memory <- max(current_tracking$peak_system_memory, memory_info$system_memory_mb)
    
    assign("MEMORY_TRACKING", current_tracking, envir = .GlobalEnv)
  }
  
  if(return_info) {
    return(memory_info)
  } else {
    return(memory_info)
  }
}

#' Aggressive garbage collection and cleanup
aggressive_cleanup <- function(verbose = TRUE) {
  if (verbose) message("🧹 Starting memory cleanup...")
  
  # Close any lingering file/HTTP/socket connections first
  try(closeAllConnections(), silent = TRUE)
  
  initial_memory <- get_memory_usage()
  
  # Muffle just the "closing unused connection" warning during GC
  muffle_conn_warnings <- function(expr) {
    withCallingHandlers(expr, warning = function(w) {
      if (grepl("closing unused connection", conditionMessage(w), fixed = TRUE)) {
        invokeRestart("muffleWarning")
      }
    })
  }
  
  # Multiple garbage collections
  for (i in 1:3) {
    muffle_conn_warnings(gc(verbose = FALSE, full = TRUE))
    Sys.sleep(0.05)
  }
  
  # Clean up temp variables
  temp_vars <- c("temp_result","temp_data","temp_text","temp_chunks",
                 "temp_pdf","temp_ocr","intermediate_result")
  for (var in temp_vars) if (exists(var, envir = .GlobalEnv)) rm(list = var, envir = .GlobalEnv)
  
  final_memory <- get_memory_usage()
  memory_freed <- initial_memory$r_memory_mb - final_memory$r_memory_mb
  if (verbose && memory_freed > 0) message(sprintf("✅ Cleanup completed: %.1fMB freed", memory_freed))
  invisible(memory_freed)
}

#' Clean up after processing a PDF
cleanup_after_pdf <- function(pdf_result = NULL, verbose = FALSE) {
  if(verbose) message("🧽 PDF cleanup...")
  
  # Clear large objects from result
  if(!is.null(pdf_result) && is.list(pdf_result)) {
    if("ocr_images" %in% names(pdf_result)) pdf_result$ocr_images <- NULL
    if("raw_pages" %in% names(pdf_result)) pdf_result$raw_pages <- NULL
  }
  
  aggressive_cleanup(verbose = verbose)
  return(invisible(TRUE))
}

# ---- MEMORY SAFETY FUNCTIONS ----

#' Check if memory usage is safe
is_memory_safe <- function(max_memory_mb = 4000, verbose = TRUE) {
  memory_info <- get_memory_usage()
  is_safe <- memory_info$system_memory_mb < max_memory_mb
  
  if(!is_safe && verbose) {
    message(sprintf("🚨 MEMORY WARNING: %.1fMB used, limit: %.1fMB", 
                    memory_info$system_memory_mb, max_memory_mb))
  }
  
  return(is_safe)
}

#' Wait for memory to be available
wait_for_memory <- function(max_memory_mb = 4000, max_wait_seconds = 60, cleanup_interval = 10) {
  start_time <- Sys.time()
  
  while(difftime(Sys.time(), start_time, units = "secs") < max_wait_seconds) {
    if(is_memory_safe(max_memory_mb, verbose = FALSE)) {
      return(TRUE)
    }
    
    message("⏳ Waiting for memory...")
    aggressive_cleanup(verbose = TRUE)
    Sys.sleep(cleanup_interval)
  }
  
  message("🚨 Memory timeout")
  return(FALSE)
}


detect_memory_leaks <- function(threshold_mb = 500) {
  if (!exists("MEMORY_TRACKING", envir = .GlobalEnv)) {
    return(list(leak_detected = FALSE, reason = "No tracking data"))
  }
  
  tracking <- get("MEMORY_TRACKING", envir = .GlobalEnv)
  
  if (length(tracking$tracking_points) < 3) {
    return(list(leak_detected = FALSE, reason = "Insufficient data points"))
  }
  
  # Check memory trend
  recent_points <- tail(tracking$tracking_points, 5)
  memory_values <- sapply(recent_points, function(p) p$r_memory)
  
  # Calculate trend slope
  trend_slope <- coef(lm(memory_values ~ seq_along(memory_values)))[2]
  leak_detected <- trend_slope > (threshold_mb / length(memory_values))
  
  return(list(
    leak_detected = leak_detected,
    trend_slope_mb = round(trend_slope, 2),
    recommendation = if (leak_detected) "Aggressive cleanup recommended" else "Memory stable"
  ))
}

# ---- BATCH PROCESSING FUNCTIONS ----

#' Calculate optimal batch size
calculate_batch_size <- function(num_files, avg_file_size_mb = 150, 
                                 memory_limit_mb = 4000, safety_factor = 0.5) {
  memory_per_file <- avg_file_size_mb * 2  # Processing overhead
  safe_memory_limit <- memory_limit_mb * safety_factor
  batch_size <- floor(safe_memory_limit / memory_per_file)
  batch_size <- max(1, min(batch_size, num_files, 8))  # Reasonable bounds
  
  message(sprintf("📊 Calculated batch size: %d files (Memory: %.1fMB limit, %.1fMB per file estimated)", 
                  batch_size, memory_limit_mb, memory_per_file))
  
  return(batch_size)
}

#' Process files in memory-safe batches
#' Process files in memory-safe batches
process_files_in_batches <- function(files, processing_function, batch_size = NULL,
                                     memory_limit_mb = 4000, verbose = TRUE,
                                     cfg = if(exists("CONFIG")) CONFIG else NULL) {
  num_files <- length(files)
  
  if(is.null(batch_size)) {
    batch_size <- calculate_batch_size(num_files, memory_limit_mb = memory_limit_mb)
  }
  
  all_results <- list()
  num_batches <- ceiling(num_files / batch_size)
  
  for(batch_num in 1:num_batches) {
    if(verbose) {
      message(sprintf("📦 Processing batch %d/%d...", batch_num, num_batches))
    }
    
    # Calculate batch indices
    start_idx <- (batch_num - 1) * batch_size + 1
    end_idx <- min(batch_num * batch_size, num_files)
    batch_files <- files[start_idx:end_idx]
    
    # Check memory before batch
    if(!wait_for_memory(memory_limit_mb)) {
      message("🚨 Insufficient memory for batch")
      break
    }
    
    monitor_memory(sprintf("Before Batch %d", batch_num), verbose = verbose)
    
    # Process batch
    batch_results <- list()
    for(i in seq_along(batch_files)) {
      file_path <- batch_files[i]
      global_idx <- start_idx + i - 1
      
      if(verbose) {
        message(sprintf("  📄 Processing %d/%d: %s", global_idx, num_files, basename(file_path)))
      }
      
      # Process single file with proper function handling
      tryCatch({
        # FIXED: Handle both function and string inputs
        if(is.character(processing_function)) {
          # It's a string - get the actual function
          func <- get(processing_function, envir = .GlobalEnv)
          if(!is.function(func)) {
            stop("Function '", processing_function, "' not found")
          }
          # Call with cfg parameter for three-tier system
          result <- func(file_path, cfg = cfg)
        } else if(is.function(processing_function)) {
          # It's already a function - call it
          result <- processing_function(file_path, cfg = cfg)
        } else {
          stop("processing_function must be either a function or a function name")
        }
        
        batch_results[[basename(file_path)]] <- result
        cleanup_after_pdf(result, verbose = FALSE)
        
      }, error = function(e) {
        message(sprintf("❌ Error processing %s: %s", basename(file_path), e$message))
        batch_results[[basename(file_path)]] <<- list(
          success = FALSE,
          error = e$message,
          file_path = file_path,
          processing_info = list(
            processing_type = "batch_processing_error"
          )
        )
      })
      
      # Check memory during processing
      if(!is_memory_safe(memory_limit_mb, verbose = FALSE)) {
        message("⚠️ Memory cleanup during processing...")
        aggressive_cleanup(verbose = FALSE)
      }
    }
    
    # Add batch results
    all_results <- c(all_results, batch_results)
    
    # Cleanup after batch
    monitor_memory(sprintf("After Batch %d", batch_num), verbose = verbose)
    aggressive_cleanup(verbose = verbose)
    
    if(verbose) {
      message(sprintf("✅ Batch %d completed (%d files)", batch_num, length(batch_files)))
    }
  }
  
  return(all_results)
}

# ---- MEMORY TRACKING SYSTEM ----

#' Initialize memory tracking
initialize_memory_tracking <- function() {
  MEMORY_TRACKING <- list(
    enabled = TRUE,
    start_time = Sys.time(),
    tracking_points = list(),
    peak_r_memory = 0,
    peak_system_memory = 0
  )
  
  assign("MEMORY_TRACKING", MEMORY_TRACKING, envir = .GlobalEnv)
  monitor_memory("Memory Tracking Initialized", verbose = TRUE)
  message("🧠 Memory tracking system ready")
  return(invisible(TRUE))
}

#' Export memory tracking data
export_memory_tracking <- function(output_file = NULL) {
  if(!exists("MEMORY_TRACKING", envir = .GlobalEnv)) {
    message("⚠️ No memory tracking data available")
    return(NULL)
  }
  
  tracking_data <- get("MEMORY_TRACKING", envir = .GlobalEnv)
  
  summary_data <- list(
    tracking_points = length(tracking_data$tracking_points),
    start_time = tracking_data$start_time,
    end_time = Sys.time(),
    peak_r_memory = tracking_data$peak_r_memory,
    peak_system_memory = tracking_data$peak_system_memory,
    duration_minutes = as.numeric(difftime(Sys.time(), tracking_data$start_time, units = "mins"))
  )
  
  if(!is.null(output_file)) {
    tryCatch({
      saveRDS(list(summary = summary_data, detailed = tracking_data), output_file)
      message("💾 Memory tracking exported to: ", basename(output_file))
    }, error = function(e) {
      message("❌ Failed to export: ", e$message)
    })
  }
  
  return(summary_data)
}

#' Print memory usage report
print_memory_report <- function() {
  if(!exists("MEMORY_TRACKING", envir = .GlobalEnv)) {
    message("📊 No memory tracking data available")
    return()
  }
  
  tracking_data <- get("MEMORY_TRACKING", envir = .GlobalEnv)
  current_memory <- get_memory_usage()
  
  message("📊 MEMORY USAGE REPORT")
  message("======================")
  message(sprintf("Current R Memory: %.1f MB", current_memory$r_memory_mb))
  message(sprintf("Current System Memory: %.1f MB", current_memory$system_memory_mb))
  message(sprintf("Peak R Memory: %.1f MB", tracking_data$peak_r_memory))
  message(sprintf("Peak System Memory: %.1f MB", tracking_data$peak_system_memory))
  message(sprintf("Tracking Points: %d", length(tracking_data$tracking_points)))
  
  if(!is.null(tracking_data$start_time)) {
    duration <- as.numeric(difftime(Sys.time(), tracking_data$start_time, units = "mins"))
    message(sprintf("Tracking Duration: %.1f minutes", duration))
  }
  
  return(invisible(TRUE))
}

# ---- MODULE COMPLETION ----
message("✅ Memory Management Module loaded successfully")
message("🧠 Available functions:")
message("  - initialize_memory_tracking()")
message("  - monitor_memory()")
message("  - aggressive_cleanup()")
message("  - is_memory_safe()")
message("  - process_files_in_batches()")
message("  - print_memory_report()")

# ================================================================================
# End of memory_management.R module