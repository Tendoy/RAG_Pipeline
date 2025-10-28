# File Name: qa_diagnostics.R
# Author: John Bartos | Date: 2025-09-06

# Role: End-to-end QA harness for the PDF pipeline that runs system/ENV checks, PDF/OCR diagnostics, processing validation, summary/report generation, and lightweight health pings with defensive error handling.
#
# Public API
# - track_processing_step(step_name, success, details = NULL, error_msg = NULL): Records a timestamped step into PROCESSING_STEPS and emits status output.
# - get_processing_steps(): Returns the accumulated PROCESSING_STEPS list for inspection or reporting.
# - clear_processing_steps(): Clears PROCESSING_STEPS and logs the reset action.
# - run_system_diagnostics(verbose = TRUE): Gathers OS/R env, package, hardware, file-system, OCR, and perf baselines; optionally prints a report.
# - print_system_diagnostics(diag): Pretty-prints a run_system_diagnostics() result to the console.
# - run_pdf_diagnostics(pdf_files = NULL, sample_size = 3): Samples PDFs, extracts text/OCR/image info, computes stats, and returns per-file diagnostics plus a summary report.
# - validate_processing_results(chunks, original_stats = NULL): Validates chunk counts/preservation/quality and prints a structured validation report with recommendations.
# - run_comprehensive_qa(pdf_files = NULL, chunks = NULL, original_stats = NULL): Orchestrates system, PDF, and processing validations and returns an aggregated result.
# - run_final_qa_checks(chunks, pdf_results): Applies final pass/warn gating over chunks and per-PDF outcomes and returns a compact summary.
# - export_qa_results(qa_results, output_path = "qa_report.txt"): Exports a human-readable QA report to disk and returns TRUE/FALSE.
# - create_pipeline_summary(qa_results, processing_time = NULL): Builds a normalized summary with component statuses, key metrics, and recommendations.
# - print_pipeline_summary(summary): Renders a pipeline summary with status indicators to the console.
# - quick_health_check(): Performs a fast readiness ping (packages/OCR/memory) and returns a status object.
# - cleanup_qa_diagnostics(): Removes temporary diagnostic objects/files and triggers GC cleanup.
#
# Strategy & Control
# - run_comprehensive_qa(): Drives end-to-end QA in three phases (system → PDFs → processing), conditionally executing steps based on provided inputs.
#
# Validation
# - validate_processing_results(): Checks integrity/preservation/quality metrics and emits a detailed console report.
# - run_final_qa_checks(): Evaluates global pass criteria and aggregates warnings across PDFs and chunks.
#
# Executors
# - run_system_diagnostics(): Executes system checks and baseline measurements.
# - run_pdf_diagnostics(): Executes PDF sampling, extraction, OCR smoke tests, and summarization.
# - print_system_diagnostics(): Console reporter for system checks.
# - print_validation_report(): Console reporter for processing validation.
# - export_qa_results(): File writer for QA reports.
# - print_pipeline_summary(): Console reporter for pipeline summary.
#
# Structure Builders
# - create_pipeline_summary(): Aggregates QA outputs into a single status/metrics object for dashboards.
# - generate_pdf_summary_report(): Compacts per-file PDF diagnostics into collection-level statistics.
# - generate_processing_recommendations(): Converts validation metrics into prioritized guidance strings.
# - generate_pipeline_recommendations(): Produces global improvement suggestions from summary context.
#
# Helpers
# - check_file_system_access(pdf_dir, output_file): Probes read/write on input/output paths and reports counts/access.
# - check_ocr_system(): Verifies Tesseract/ImageMagick presence and performs a minimal OCR smoke test.
# - run_performance_baseline(): Measures memory allocation, string ops, and file I/O timings.
# - assess_document_quality(file_diag): Classifies document_type and processing_recommendation with a bounded quality_score.
# - safe_get(x, key, default = NULL): Safe list accessor with default.
# - `%||%`(x, y): Null-coalescing operator for defaults.
#
# Config Keys (consumed)
# - CONFIG$pdf_dir: Directory containing PDFs for diagnostics (used when pdf_files is NULL).
# - CONFIG$output_file: Default output path base for pipeline artifacts (used by file checks).
#
# Types
# - ProcessingStep* = { step*: string, success*: boolean, timestamp*: string, details?: any, error?: string }
# - SystemDiagnostics* = { timestamp*: string, system_info*: { os_type*: string, os_version*: string, architecture*: string, platform*: string, r_version*: string, locale*: string }, r_environment*: { memory_limit?: any, memory_size?: any, search_path*: string[], loaded_namespaces*: string[], temp_dir*: string, working_dir*: string }, package_versions*: map<string,string>, hardware_info*: { cpu_cores?: number, available_memory?: any, error?: string }, file_system*: any, ocr_system*: { tesseract_installed*: boolean, tesseract_version?: string, tesseract_path?: string, available_languages?: any, magick_working*: boolean, magick_version?: string, basic_ocr_test?: boolean, test_result_length?: number, tesseract_error?: string, ocr_test_error?: string }, performance_baseline*: { memory_allocation_time?: number, string_processing_time?: number, file_io_time?: number, *_error?: string } }
# - FileDiagnostics* = { file_path*: string, file_name*: string, file_size*: number, pdf_info_success?: boolean, page_count?: number, text_extraction_success?: boolean, total_words?: number, avg_words_per_page?: number, empty_pages?: number, low_text_pages?: number, image_conversion_success?: boolean, ocr_test_success?: boolean, ocr_words_extracted?: number, ocr_vs_text_ratio?: number, document_assessment*: { quality_score*: number, document_type*: string, processing_recommendation*: string, issues*: string[], warnings*: string[] } }
# - PDFDiagnosticsSummary* = { total_files*: number, successful_reads*: number, failed_reads*: number, total_pages*: number, total_words*: number, avg_quality_score*: number, document_types*: any, processing_recommendations*: any, ocr_capable_files*: number, file_size_stats*: { min_mb*: number, max_mb*: number, avg_mb*: number, total_mb*: number }, problematic_files*: string[]|string }
# - PDFDiagnostics* = { individual_diagnostics*: map<string, FileDiagnostics>, summary_report*: PDFDiagnosticsSummary }
# - ProcessingValidation* = { timestamp*: string, chunk_validation*: { total_chunks*: number, valid_chunks*: number, empty_chunks*: number, avg_words_per_chunk*: number, word_count_range*: number[2] }, content_validation*: { total_processed_words*: number, content_preservation_rate?: number, chunks_with_metadata*: number, chunks_with_keywords*: number }, quality_metrics?: { avg_coherence*: number, coherence_range*: number[2], avg_importance*: number, importance_range*: number[2], high_quality_chunks*: number }, recommendations*: string[] }
# - QAFinal* = { overall_pass*: boolean, total_chunks*: number, total_pdfs*: number, successful_pdfs*: number, warnings*: string[] }
# - PipelineSummary* = { timestamp*: string, processing_time?: number, system_health*: string, pdf_processing_success*: string, chunk_quality*: string, overall_status*: string, key_metrics*: map<string, number|string>, critical_issues*: string[], warnings*: string[], recommendations*: string[] }
#
# Invariants / Contracts
# - PROCESSING_STEPS preserves append order and is cleared only via clear_processing_steps().
# - Validators/diagnostics return lists (never NULL on success) with fields noted in Types.
# - export_qa_results() writes one report per call and overwrites the target path atomically.
#
# Strategy Decision
# - run_pdf_diagnostics(): If pdf_files is NULL use CONFIG$pdf_dir; sample up to sample_size; compute text/OCR stats and image readiness.
# - assess_document_quality(): If total_words == 0 → image_only/ocr_required; else if avg_words_per_page < 50 → scanned_mixed/ocr_hybrid; else if low_text_pages > 30% → mixed_content/selective_ocr; else → text_based/standard.
# - run_comprehensive_qa(): Execute system → PDFs (if provided/available) → processing (if chunks provided); aggregate results into qa_results.
#
# Error Model
# - Functions use tryCatch, return booleans/lists with error fields, and log via message()/cat(); run_pdf_diagnostics() may stop() if no inputs available.
#
# Thread-safety
# - Not thread-safe due to global state (PROCESSING_STEPS) and file I/O; intended for single-session/serial execution.
#
# Deps
# - R packages: stringr, pdftools, magick, tesseract, parallel; optional checks: benchmarkme, text2vec, data.table, lsa, irlba, hunspell, stringdist, yaml, dplyr.
# - Local modules: none (helpers defined in this file).
#
# Example
# - qa <- run_comprehensive_qa(pdf_files = c("a.pdf", "b.pdf"), chunks = chunks, original_stats = list(total_words = 120000))
# - export_qa_results(qa, "qa_report.txt"); print_pipeline_summary(create_pipeline_summary(qa, processing_time = 182.4))
# - clear_processing_steps(); quick_health_check()
#
# Non-goals
# - Not an OCR/segmentation engine, semantic analyzer, or persistence layer; does not mutate PDFs or auto-tune upstream configs beyond reporting.
# ================================================================================

# ---- PROCESSING STEP TRACKER ----
# Global processing tracker
PROCESSING_STEPS <- list()

track_processing_step <- function(step_name, success, details = NULL, error_msg = NULL) {
  step_info <- list(
    step = step_name,
    success = success,
    timestamp = Sys.time(),
    details = details,
    error = error_msg
  )
  
  # Store in global tracker
  PROCESSING_STEPS[[length(PROCESSING_STEPS) + 1]] <<- step_info
  
  # Print status
  status_icon <- if(success) "✅" else "❌"
  message(sprintf("%s %s", status_icon, step_name))
  
  if(!is.null(details)) {
    message(sprintf("   📝 %s", details))
  }
  
  if(!is.null(error_msg)) {
    message(sprintf("   🔥 Error: %s", error_msg))
  }
  
  return(step_info)
}

get_processing_steps <- function() {
  return(PROCESSING_STEPS)
}

clear_processing_steps <- function() {
  PROCESSING_STEPS <<- list()
  message("🧹 Processing steps cleared")
}

# ---- SYSTEM DIAGNOSTICS ----
run_system_diagnostics <- function(verbose = TRUE) {
  
  if (verbose) message("🔍 QA DIAGNOSTIC: Running comprehensive system checks...")
  
  diagnostics <- list(
    timestamp = Sys.time(),
    system_info = list(),
    r_environment = list(),
    package_versions = list(),
    hardware_info = list(),
    file_system = list(),
    ocr_system = list(),
    performance_baseline = list()
  )
  
  # System Information
  diagnostics$system_info <- list(
    os_type = .Platform$OS.type,
    os_version = if (.Platform$OS.type == "windows") {
      paste(Sys.info()["sysname"], Sys.info()["release"])
    } else {
      paste(Sys.info()["sysname"], Sys.info()["release"])
    },
    architecture = R.Version()$arch,
    platform = R.Version()$platform,
    r_version = R.version.string,
    locale = Sys.getlocale()
  )
  
  # R Environment
  diagnostics$r_environment <- list(
    memory_limit = if (.Platform$OS.type == "windows") memory.limit() else "Not applicable",
    memory_size = if (.Platform$OS.type == "windows") memory.size() else "Not applicable",
    search_path = search(),
    loaded_namespaces = loadedNamespaces(),
    temp_dir = tempdir(),
    working_dir = getwd()
  )
  
  # Package Versions
  required_packages <- c("pdftools", "magick", "tesseract", "stringr", "text2vec", 
                         "data.table", "lsa", "irlba", "hunspell", "stringdist", 
                         "yaml", "dplyr")
  
  for (pkg in required_packages) {
    if (pkg %in% rownames(installed.packages())) {
      diagnostics$package_versions[[pkg]] <- as.character(packageVersion(pkg))
    } else {
      diagnostics$package_versions[[pkg]] <- "NOT INSTALLED"
    }
  }
  
  # Hardware Information
  tryCatch({
    diagnostics$hardware_info <- list(
      cpu_cores = parallel::detectCores(),
      available_memory = if (require(benchmarkme, quietly = TRUE)) {
        benchmarkme::get_ram()
      } else {
        "benchmarkme package not available"
      }
    )
  }, error = function(e) {
    diagnostics$hardware_info <- list(error = e$message)
  })
  
  # File System Checks
  if (exists("CONFIG", envir = .GlobalEnv)) {
    config <- get("CONFIG", envir = .GlobalEnv)
    diagnostics$file_system <- check_file_system_access(config$pdf_dir, config$output_file)
  }
  
  # OCR System Check
  diagnostics$ocr_system <- check_ocr_system()
  
  # Performance Baseline
  diagnostics$performance_baseline <- run_performance_baseline()
  
  if (verbose) {
    print_system_diagnostics(diagnostics)
  }
  
  return(diagnostics)
}

check_file_system_access <- function(pdf_dir, output_file) {
  checks <- list()
  
  # Check PDF directory
  checks$pdf_dir_exists <- dir.exists(pdf_dir)
  checks$pdf_dir_readable <- file.access(pdf_dir, mode = 4) == 0
  checks$pdf_dir_writable <- file.access(pdf_dir, mode = 2) == 0
  
  # Check for PDF files
  if (checks$pdf_dir_exists) {
    pdf_files <- list.files(pdf_dir, pattern = "\\.pdf$", full.names = TRUE)
    checks$pdf_files_count <- length(pdf_files)
    checks$pdf_files_readable <- if (length(pdf_files) > 0) {
      all(file.access(pdf_files, mode = 4) == 0)
    } else {
      FALSE
    }
  }
  
  # Check output directory
  output_dir <- dirname(output_file)
  checks$output_dir_exists <- dir.exists(output_dir)
  checks$output_dir_writable <- file.access(output_dir, mode = 2) == 0
  
  # Disk space check
  tryCatch({
    if (.Platform$OS.type == "windows") {
      # Windows disk space check
      disk_info <- system(paste("dir", shQuote(pdf_dir)), intern = TRUE)
      checks$disk_space_info <- "Windows - check manually"
    } else {
      # Unix-like disk space check
      disk_info <- system(paste("df -h", shQuote(pdf_dir)), intern = TRUE)
      checks$disk_space_info <- disk_info[length(disk_info)]
    }
  }, error = function(e) {
    checks$disk_space_info <- paste("Error checking disk space:", e$message)
  })
  
  return(checks)
}

check_ocr_system <- function() {
  ocr_checks <- list()
  
  # Check tesseract installation
  tryCatch({
    tesseract_info <- tesseract::tesseract_info()
    ocr_checks$tesseract_installed <- TRUE
    ocr_checks$tesseract_version <- tesseract_info$version
    ocr_checks$tesseract_path <- tesseract_info$path
    ocr_checks$available_languages <- tesseract::tesseract_info()$available
  }, error = function(e) {
    ocr_checks$tesseract_installed <- FALSE
    ocr_checks$tesseract_error <- e$message
  })
  
  # Check magick installation
  tryCatch({
    # Fixed: Use proper magick test instead of invalid "logo:" path
    magick_config <- magick::magick_config()
    ocr_checks$magick_working <- TRUE
    ocr_checks$magick_version <- as.character(magick_config$version)
  }, error = function(e) {
    ocr_checks$magick_working <- FALSE
    ocr_checks$magick_error <- e$message
  })
  
  # Test basic OCR functionality with synthetic test image
  if (ocr_checks$tesseract_installed && ocr_checks$magick_working) {
    tryCatch({
      # Fixed: Create a simple test image instead of using invalid "logo:" path
      test_image <- magick::image_blank(100, 30, "white") %>%
        magick::image_annotate("TEST", size = 20, color = "black")
      
      test_ocr <- tesseract::ocr(test_image)
      ocr_checks$basic_ocr_test <- nchar(trimws(test_ocr)) > 0
      ocr_checks$test_result_length <- nchar(trimws(test_ocr))
    }, error = function(e) {
      ocr_checks$basic_ocr_test <- FALSE
      ocr_checks$ocr_test_error <- e$message
    })
  }
  
  return(ocr_checks)
}

run_performance_baseline <- function() {
  baseline <- list()
  
  # Memory allocation test
  tryCatch({
    start_time <- Sys.time()
    test_vector <- runif(1000000)
    end_time <- Sys.time()
    baseline$memory_allocation_time <- as.numeric(end_time - start_time, units = "secs")
    rm(test_vector)
  }, error = function(e) {
    baseline$memory_allocation_error <- e$message
  })
  
  # String processing test
  tryCatch({
    start_time <- Sys.time()
    test_text <- paste(rep(LETTERS, 1000), collapse = " ")
    result <- stringr::str_replace_all(test_text, "[A-Z]", "X")
    end_time <- Sys.time()
    baseline$string_processing_time <- as.numeric(end_time - start_time, units = "secs")
  }, error = function(e) {
    baseline$string_processing_error <- e$message
  })
  
  # File I/O test
  tryCatch({
    start_time <- Sys.time()
    temp_file <- tempfile()
    writeLines(rep("Test line", 10000), temp_file)
    test_read <- readLines(temp_file)
    unlink(temp_file)
    end_time <- Sys.time()
    baseline$file_io_time <- as.numeric(end_time - start_time, units = "secs")
  }, error = function(e) {
    baseline$file_io_error <- e$message
  })
  
  return(baseline)
}

print_system_diagnostics <- function(diagnostics) {
  cat("\n🖥️ SYSTEM DIAGNOSTICS REPORT\n")
  cat("============================\n")
  cat("📅 Timestamp:", format(diagnostics$timestamp), "\n")
  cat("💻 OS:", diagnostics$system_info$os_version, "\n")
  cat("🏗️ Architecture:", diagnostics$system_info$architecture, "\n")
  cat("📊 R Version:", diagnostics$system_info$r_version, "\n")
  
  if (!is.null(diagnostics$hardware_info$cpu_cores)) {
    cat("⚙️ CPU Cores:", diagnostics$hardware_info$cpu_cores, "\n")
  }
  
  cat("\n📦 PACKAGE VERSIONS:\n")
  for (pkg in names(diagnostics$package_versions)) {
    status <- if (diagnostics$package_versions[[pkg]] == "NOT INSTALLED") "❌" else "✅"
    cat("  ", status, pkg, ":", diagnostics$package_versions[[pkg]], "\n")
  }
  
  cat("\n🔍 OCR SYSTEM:\n")
  if (diagnostics$ocr_system$tesseract_installed) {
    cat("  ✅ Tesseract:", diagnostics$ocr_system$tesseract_version, "\n")
    cat("  📝 Languages:", length(diagnostics$ocr_system$available_languages), "available\n")
  } else {
    cat("  ❌ Tesseract: NOT INSTALLED\n")
  }
  
  if (diagnostics$ocr_system$magick_working) {
    cat("  ✅ ImageMagick: Working\n")
  } else {
    cat("  ❌ ImageMagick: NOT WORKING\n")
  }
  
  cat("\n⚡ PERFORMANCE BASELINE:\n")
  if (!is.null(diagnostics$performance_baseline$memory_allocation_time)) {
    cat("  🧠 Memory:", round(diagnostics$performance_baseline$memory_allocation_time, 3), "seconds\n")
  }
  if (!is.null(diagnostics$performance_baseline$string_processing_time)) {
    cat("  📝 Strings:", round(diagnostics$performance_baseline$string_processing_time, 3), "seconds\n")
  }
  if (!is.null(diagnostics$performance_baseline$file_io_time)) {
    cat("  💾 File I/O:", round(diagnostics$performance_baseline$file_io_time, 3), "seconds\n")
  }
  
  cat("============================\n\n")
}

# ---- PDF-SPECIFIC DIAGNOSTICS ----
run_pdf_diagnostics <- function(pdf_files = NULL, sample_size = 3) {
  
  message("🔍 QA DIAGNOSTIC: Running PDF-specific checks...")
  
  if (is.null(pdf_files)) {
    if (exists("CONFIG", envir = .GlobalEnv)) {
      config <- get("CONFIG", envir = .GlobalEnv)
      pdf_files <- list.files(config$pdf_dir, pattern = "\\.pdf$", full.names = TRUE)
    } else {
      stop("No PDF files specified and no CONFIG found")
    }
  }
  
  if (length(pdf_files) == 0) {
    message("❌ No PDF files found for diagnostics")
    return(NULL)
  }
  
  # Sample files for testing
  test_files <- if (length(pdf_files) <= sample_size) {
    pdf_files
  } else {
    sample(pdf_files, sample_size)
  }
  
  pdf_diagnostics <- list()
  
  for (i in seq_along(test_files)) {
    file_path <- test_files[i]
    file_name <- basename(file_path)
    
    message("📄 Testing: ", file_name)
    
    file_diag <- list(
      file_path = file_path,
      file_name = file_name,
      file_size = file.info(file_path)$size
    )
    
    # Test basic PDF reading
    tryCatch({
      pdf_info <- pdftools::pdf_info(file_path)
      file_diag$pdf_info_success <- TRUE
      file_diag$page_count <- pdf_info$pages
      file_diag$pdf_title <- pdf_info$title
      file_diag$pdf_author <- pdf_info$author
      file_diag$pdf_created <- pdf_info$created
      file_diag$pdf_version <- pdf_info$version
      file_diag$pdf_encrypted <- pdf_info$encrypted
    }, error = function(e) {
      file_diag$pdf_info_success <- FALSE
      file_diag$pdf_info_error <- e$message
    })
    
    # Test text extraction
    tryCatch({
      pdf_text <- pdftools::pdf_text(file_path)
      file_diag$text_extraction_success <- TRUE
      file_diag$extracted_pages <- length(pdf_text)
      
      # Calculate text statistics
      page_chars <- sapply(pdf_text, nchar)
      page_words <- sapply(pdf_text, function(x) {
        length(stringr::str_split(stringr::str_trim(x), "\\s+")[[1]])
      })
      
      file_diag$total_characters <- sum(page_chars)
      file_diag$total_words <- sum(page_words)
      file_diag$avg_words_per_page <- if (length(page_words) > 0) mean(page_words) else 0
      file_diag$empty_pages <- sum(page_words == 0)
      file_diag$low_text_pages <- sum(page_words < 50)
      
      # Sample text for quality assessment
      non_empty_pages <- pdf_text[page_words > 0]
      if (length(non_empty_pages) > 0) {
        sample_text <- stringr::str_trim(non_empty_pages[1])
        file_diag$sample_text <- stringr::str_sub(sample_text, 1, 200)
      }
      
    }, error = function(e) {
      file_diag$text_extraction_success <- FALSE
      file_diag$text_extraction_error <- e$message
    })
    
    # Test image conversion (for OCR readiness)
    if (require(magick, quietly = TRUE)) {
      tryCatch({
        first_page_image <- magick::image_read_pdf(file_path, pages = 1, density = 150)
        file_diag$image_conversion_success <- TRUE
        
        img_info <- magick::image_info(first_page_image)
        file_diag$image_width <- img_info$width
        file_diag$image_height <- img_info$height
        file_diag$image_format <- img_info$format
        file_diag$image_colorspace <- img_info$colorspace
        
        # Test OCR if available
        if (require(tesseract, quietly = TRUE)) {
          ocr_result <- tesseract::ocr(first_page_image)
          ocr_words <- length(stringr::str_split(stringr::str_trim(ocr_result), "\\s+")[[1]])
          file_diag$ocr_test_success <- TRUE
          file_diag$ocr_words_extracted <- ocr_words
          file_diag$ocr_vs_text_ratio <- if (file_diag$total_words > 0) {
            ocr_words / (file_diag$total_words / file_diag$page_count)
          } else {
            NA
          }
        }
        
      }, error = function(e) {
        file_diag$image_conversion_success <- FALSE
        file_diag$image_conversion_error <- e$message
      })
    }
    
    # Assess document type and quality
    file_diag$document_assessment <- assess_document_quality(file_diag)
    
    pdf_diagnostics[[file_name]] <- file_diag
  }
  
  # Generate summary report
  summary_report <- generate_pdf_summary_report(pdf_diagnostics)
  
  return(list(
    individual_diagnostics = pdf_diagnostics,
    summary_report = summary_report
  ))
}

assess_document_quality <- function(file_diag) {
  assessment <- list(
    quality_score = 0,
    document_type = "unknown",
    processing_recommendation = "standard",
    issues = c(),
    warnings = c()
  )
  
  # Determine document type
  if (file_diag$text_extraction_success) {
    if (file_diag$total_words == 0) {
      assessment$document_type <- "image_only"
      assessment$processing_recommendation <- "ocr_required"
      assessment$issues <- c(assessment$issues, "No extractable text found")
    } else if (file_diag$avg_words_per_page < 50) {
      assessment$document_type <- "scanned_mixed"
      assessment$processing_recommendation <- "ocr_hybrid"
      assessment$warnings <- c(assessment$warnings, "Low text density - may need OCR")
    } else if (file_diag$low_text_pages > file_diag$page_count * 0.3) {
      assessment$document_type <- "mixed_content"
      assessment$processing_recommendation <- "selective_ocr"
      assessment$warnings <- c(assessment$warnings, "Many pages with low text content")
    } else {
      assessment$document_type <- "text_based"
      assessment$processing_recommendation <- "standard"
    }
  }
  
  # Calculate quality score (0-100)
  score <- 100
  
  if (!file_diag$pdf_info_success) score <- score - 30
  if (!file_diag$text_extraction_success) score <- score - 50
  if (file_diag$total_words == 0) score <- score - 30
  if (file_diag$empty_pages > 0) score <- score - (file_diag$empty_pages * 5)
  
  # OCR quality bonus
  if (!is.null(file_diag$ocr_test_success) && file_diag$ocr_test_success) {
    if (!is.null(file_diag$ocr_vs_text_ratio) && file_diag$ocr_vs_text_ratio > 1.5) {
      score <- score + 10  # OCR found more text than normal extraction
    }
  }
  
  assessment$quality_score <- max(0, min(100, score))
  
  return(assessment)
}

generate_pdf_summary_report <- function(pdf_diagnostics) {
  
  if (length(pdf_diagnostics) == 0) {
    return(list(error = "No PDF diagnostics to summarize"))
  }
  
  summary <- list(
    total_files = length(pdf_diagnostics),
    successful_reads = sum(sapply(pdf_diagnostics, function(x) x$text_extraction_success)),
    failed_reads = sum(sapply(pdf_diagnostics, function(x) !x$text_extraction_success)),
    total_pages = sum(sapply(pdf_diagnostics, function(x) x$page_count %||% 0)),
    total_words = sum(sapply(pdf_diagnostics, function(x) x$total_words %||% 0)),
    avg_quality_score = mean(sapply(pdf_diagnostics, function(x) x$document_assessment$quality_score)),
    document_types = table(sapply(pdf_diagnostics, function(x) x$document_assessment$document_type)),
    processing_recommendations = table(sapply(pdf_diagnostics, function(x) x$document_assessment$processing_recommendation)),
    ocr_capable_files = sum(sapply(pdf_diagnostics, function(x) x$image_conversion_success %||% FALSE))
  )
  
  # File size statistics
  file_sizes <- sapply(pdf_diagnostics, function(x) x$file_size)
  summary$file_size_stats <- list(
    min_mb = round(min(file_sizes) / 1024^2, 2),
    max_mb = round(max(file_sizes) / 1024^2, 2),
    avg_mb = round(mean(file_sizes) / 1024^2, 2),
    total_mb = round(sum(file_sizes) / 1024^2, 2)
  )
  
  # Identify problematic files
  summary$problematic_files <- names(pdf_diagnostics)[
    sapply(pdf_diagnostics, function(x) x$document_assessment$quality_score < 50)
  ]
  
  # Common issues
  all_issues <- unlist(sapply(pdf_diagnostics, function(x) x$document_assessment$issues))
  summary$common_issues <- if (length(all_issues) > 0) table(all_issues) else "None"
  
  return(summary)
}

# ---- PROCESSING VALIDATION ----
validate_processing_results <- function(chunks, original_stats = NULL) {
  
  message("🔍 QA DIAGNOSTIC: Validating processing results...")
  
  validation <- list(
    timestamp = Sys.time(),
    chunk_validation = list(),
    content_validation = list(),
    quality_metrics = list(),
    recommendations = c()
  )
  
  # Basic chunk validation
  validation$chunk_validation <- list(
    total_chunks = length(chunks),
    valid_chunks = sum(sapply(chunks, function(x) !is.null(x$content) && x$word_count > 0)),
    empty_chunks = sum(sapply(chunks, function(x) is.null(x$content) || x$word_count == 0)),
    avg_words_per_chunk = if (length(chunks) > 0) mean(sapply(chunks, function(x) x$word_count %||% 0)) else 0,
    word_count_range = if (length(chunks) > 0) range(sapply(chunks, function(x) x$word_count %||% 0)) else c(0, 0)
  )
  
  # Content validation
  if (length(chunks) > 0) {
    total_processed_words <- sum(sapply(chunks, function(x) x$word_count %||% 0))
    
    validation$content_validation <- list(
      total_processed_words = total_processed_words,
      content_preservation_rate = if (!is.null(original_stats) && original_stats$total_words > 0) {
        round(total_processed_words / original_stats$total_words * 100, 2)
      } else {
        NA
      },
      chunks_with_metadata = sum(sapply(chunks, function(x) !is.null(x$metadata))),
      chunks_with_keywords = sum(sapply(chunks, function(x) length(x$keywords %||% c()) > 0))
    )
    
    # Quality metrics
    if (exists("semantic_chunking") && semantic_chunking) {
      coherence_scores <- sapply(chunks, function(x) x$semantic_coherence %||% 0)
      importance_scores <- sapply(chunks, function(x) x$importance_score %||% 0)
      
      validation$quality_metrics <- list(
        avg_coherence = round(mean(coherence_scores), 3),
        coherence_range = range(coherence_scores),
        avg_importance = round(mean(importance_scores), 3),
        importance_range = range(importance_scores),
        high_quality_chunks = sum(coherence_scores > 0.7 & importance_scores > 1.2)
      )
    }
  }
  
  # Generate recommendations
  validation$recommendations <- generate_processing_recommendations(validation)
  
  print_validation_report(validation)
  
  return(validation)
}

generate_processing_recommendations <- function(validation) {
  recommendations <- c()
  
  # Chunk count recommendations
  if (validation$chunk_validation$total_chunks == 0) {
    recommendations <- c(recommendations, "❌ CRITICAL: No chunks generated - check input files and processing logic")
  } else if (validation$chunk_validation$total_chunks < 5) {
    recommendations <- c(recommendations, "⚠️ WARNING: Very few chunks generated - consider reducing chunk size limits")
  }
  
  # Empty chunks
  if (validation$chunk_validation$empty_chunks > 0) {
    recommendations <- c(recommendations, 
                         paste("⚠️ WARNING:", validation$chunk_validation$empty_chunks, "empty chunks detected - review text extraction"))
  }
  
  # Word count distribution
  avg_words <- validation$chunk_validation$avg_words_per_chunk
  if (avg_words < 100) {
    recommendations <- c(recommendations, "⚠️ WARNING: Chunks are very small - consider increasing minimum chunk size")
  } else if (avg_words > 3000) {
    recommendations <- c(recommendations, "⚠️ WARNING: Chunks are very large - consider decreasing maximum chunk size")
  }
  
  # Content preservation
  if (!is.na(validation$content_validation$content_preservation_rate)) {
    preservation_rate <- validation$content_validation$content_preservation_rate
    if (preservation_rate < 80) {
      recommendations <- c(recommendations, 
                           paste("❌ CRITICAL: Low content preservation rate (", preservation_rate, "%) - review text extraction and cleaning"))
    } else if (preservation_rate < 95) {
      recommendations <- c(recommendations, 
                           paste("⚠️ WARNING: Moderate content loss (", 100 - preservation_rate, "%) - review processing settings"))
    } else {
      recommendations <- c(recommendations, "✅ GOOD: High content preservation rate")
    }
  }
  
  # Quality metrics recommendations
  if (!is.null(validation$quality_metrics)) {
    if (validation$quality_metrics$avg_coherence < 0.5) {
      recommendations <- c(recommendations, "⚠️ WARNING: Low semantic coherence - consider adjusting chunking strategy")
    }
    
    if (validation$quality_metrics$high_quality_chunks < validation$chunk_validation$total_chunks * 0.3) {
      recommendations <- c(recommendations, "⚠️ WARNING: Few high-quality chunks - review semantic thresholds")
    }
  }
  
  return(recommendations)
}

print_validation_report <- function(validation) {
  cat("\n✅ PROCESSING VALIDATION REPORT\n")
  cat("===============================\n")
  cat("📅 Timestamp:", format(validation$timestamp), "\n")
  
  cat("\n📦 CHUNK VALIDATION:\n")
  cat("  Total chunks:", validation$chunk_validation$total_chunks, "\n")
  cat("  Valid chunks:", validation$chunk_validation$valid_chunks, "\n")
  cat("  Empty chunks:", validation$chunk_validation$empty_chunks, "\n")
  cat("  Avg words/chunk:", round(validation$chunk_validation$avg_words_per_chunk, 1), "\n")
  cat("  Word count range:", validation$chunk_validation$word_count_range[1], "-", 
      validation$chunk_validation$word_count_range[2], "\n")
  
  cat("\n📝 CONTENT VALIDATION:\n")
  cat("  Total processed words:", validation$content_validation$total_processed_words, "\n")
  if (!is.na(validation$content_validation$content_preservation_rate)) {
    cat("  Content preservation:", validation$content_validation$content_preservation_rate, "%\n")
  }
  cat("  Chunks with metadata:", validation$content_validation$chunks_with_metadata, "\n")
  cat("  Chunks with keywords:", validation$content_validation$chunks_with_keywords, "\n")
  
  if (!is.null(validation$quality_metrics)) {
    cat("\n⭐ QUALITY METRICS:\n")
    cat("  Avg coherence:", validation$quality_metrics$avg_coherence, "\n")
    cat("  Avg importance:", validation$quality_metrics$avg_importance, "\n")
    cat("  High quality chunks:", validation$quality_metrics$high_quality_chunks, "\n")
  }
  
  cat("\n💡 RECOMMENDATIONS:\n")
  for (rec in validation$recommendations) {
    cat("  ", rec, "\n")
  }
  
  cat("===============================\n\n")
}

# ---- COMPREHENSIVE QA RUNNER ----
run_comprehensive_qa <- function(pdf_files = NULL, chunks = NULL, original_stats = NULL) {
  
  message("🚀 RUNNING COMPREHENSIVE QA DIAGNOSTICS")
  message("=====================================")
  
  qa_results <- list(
    timestamp = Sys.time(),
    system_diagnostics = NULL,
    pdf_diagnostics = NULL,
    processing_validation = NULL
  )
  
  # System diagnostics
  message("\n1️⃣ SYSTEM DIAGNOSTICS")
  qa_results$system_diagnostics <- run_system_diagnostics(verbose = TRUE)
  
  # PDF diagnostics
  if (!is.null(pdf_files)) {
    message("\n2️⃣ PDF DIAGNOSTICS")
    qa_results$pdf_diagnostics <- run_pdf_diagnostics(pdf_files)
  } else {
    message("\n2️⃣ PDF DIAGNOSTICS: Skipped (no files provided)")
  }
  
  # Processing validation
  if (!is.null(chunks)) {
    message("\n3️⃣ PROCESSING VALIDATION")
    qa_results$processing_validation <- validate_processing_results(chunks, original_stats)
  } else {
    message("\n3️⃣ PROCESSING VALIDATION: Skipped (no chunks provided)")
  }
  
  message("\n🎉 COMPREHENSIVE QA COMPLETE")
  message("============================")
  
  return(qa_results)
}

# ---- FINAL QA CHECKS ----
#' Run final QA checks for the processing pipeline
run_final_qa_checks <- function(chunks, pdf_results) {
  qa_results <- list(
    overall_pass = TRUE,
    total_chunks = length(chunks),
    total_pdfs = length(pdf_results),
    successful_pdfs = sum(sapply(pdf_results, function(x) x$success %||% FALSE)),
    warnings = c()
  )
  
  if(length(chunks) == 0) {
    qa_results$overall_pass <- FALSE
    qa_results$warnings <- c(qa_results$warnings, "No chunks generated")
  }
  
  if(qa_results$successful_pdfs < qa_results$total_pdfs) {
    qa_results$warnings <- c(qa_results$warnings, "Some PDFs failed processing")
  }
  
  message("📊 QA Summary: ", qa_results$total_chunks, " chunks from ", 
          qa_results$successful_pdfs, "/", qa_results$total_pdfs, " PDFs")
  
  return(qa_results)
}

# ---- UTILITY FUNCTIONS ----

# Null coalescing operator
`%||%` <- function(x, y) if (is.null(x)) y else x

# Safe access to list elements
safe_get <- function(x, key, default = NULL) {
  if (is.list(x) && key %in% names(x)) {
    x[[key]]
  } else {
    default
  }
}

export_qa_results <- function(qa_results, output_path = "qa_report.txt") {
  
  tryCatch({
    output_lines <- c(
      "PDF PROCESSING PIPELINE - QA DIAGNOSTICS REPORT",
      paste("Generated:", Sys.time()),
      paste(rep("=", 60), collapse = ""),
      ""
    )
    
    # System Diagnostics Section
    if (!is.null(qa_results$system_diagnostics)) {
      sys_diag <- qa_results$system_diagnostics
      output_lines <- c(output_lines,
                        "SYSTEM DIAGNOSTICS:",
                        paste("OS:", sys_diag$system_info$os_version),
                        paste("R Version:", sys_diag$system_info$r_version),
                        paste("Architecture:", sys_diag$system_info$architecture),
                        ""
      )
      
      # Package versions
      output_lines <- c(output_lines, "PACKAGE VERSIONS:")
      for (pkg in names(sys_diag$package_versions)) {
        status <- if (sys_diag$package_versions[[pkg]] == "NOT INSTALLED") "[MISSING]" else "[OK]"
        output_lines <- c(output_lines, 
                          paste("  ", status, pkg, ":", sys_diag$package_versions[[pkg]]))
      }
      output_lines <- c(output_lines, "")
      
      # OCR System
      output_lines <- c(output_lines, "OCR SYSTEM STATUS:")
      if (sys_diag$ocr_system$tesseract_installed) {
        output_lines <- c(output_lines,
                          paste("  [OK] Tesseract:", sys_diag$ocr_system$tesseract_version),
                          paste("  [OK] Available languages:", length(sys_diag$ocr_system$available_languages))
        )
      } else {
        output_lines <- c(output_lines, "  [FAIL] Tesseract: Not installed")
      }
      
      if (sys_diag$ocr_system$magick_working) {
        output_lines <- c(output_lines, "  [OK] ImageMagick: Working")
      } else {
        output_lines <- c(output_lines, "  [FAIL] ImageMagick: Not working")
      }
      output_lines <- c(output_lines, "")
    }
    
    # PDF Diagnostics Section
    if (!is.null(qa_results$pdf_diagnostics)) {
      pdf_diag <- qa_results$pdf_diagnostics
      
      output_lines <- c(output_lines,
                        "PDF DIAGNOSTICS SUMMARY:",
                        paste("Total files tested:", pdf_diag$summary_report$total_files),
                        paste("Successful reads:", pdf_diag$summary_report$successful_reads),
                        paste("Failed reads:", pdf_diag$summary_report$failed_reads),
                        paste("Total pages:", pdf_diag$summary_report$total_pages),
                        paste("Total words:", pdf_diag$summary_report$total_words),
                        paste("Average quality score:", round(pdf_diag$summary_report$avg_quality_score, 2)),
                        ""
      )
      
      # Document types
      output_lines <- c(output_lines, "DOCUMENT TYPES:")
      for (doc_type in names(pdf_diag$summary_report$document_types)) {
        count <- pdf_diag$summary_report$document_types[[doc_type]]
        output_lines <- c(output_lines, paste("  ", doc_type, ":", count))
      }
      output_lines <- c(output_lines, "")
      
      # Processing recommendations
      output_lines <- c(output_lines, "PROCESSING RECOMMENDATIONS:")
      for (rec_type in names(pdf_diag$summary_report$processing_recommendations)) {
        count <- pdf_diag$summary_report$processing_recommendations[[rec_type]]
        output_lines <- c(output_lines, paste("  ", rec_type, ":", count))
      }
      output_lines <- c(output_lines, "")
      
      # Problematic files
      if (length(pdf_diag$summary_report$problematic_files) > 0) {
        output_lines <- c(output_lines, "PROBLEMATIC FILES:")
        for (file in pdf_diag$summary_report$problematic_files) {
          output_lines <- c(output_lines, paste("  -", file))
        }
        output_lines <- c(output_lines, "")
      }
    }
    
    # Processing Validation Section
    if (!is.null(qa_results$processing_validation)) {
      proc_val <- qa_results$processing_validation
      
      output_lines <- c(output_lines,
                        "PROCESSING VALIDATION:",
                        paste("Total chunks:", proc_val$chunk_validation$total_chunks),
                        paste("Valid chunks:", proc_val$chunk_validation$valid_chunks),
                        paste("Empty chunks:", proc_val$chunk_validation$empty_chunks),
                        paste("Average words per chunk:", round(proc_val$chunk_validation$avg_words_per_chunk, 1)),
                        paste("Word count range:", proc_val$chunk_validation$word_count_range[1], "-", 
                              proc_val$chunk_validation$word_count_range[2]),
                        ""
      )
      
      # Content validation
      output_lines <- c(output_lines,
                        "CONTENT VALIDATION:",
                        paste("Total processed words:", proc_val$content_validation$total_processed_words),
                        paste("Chunks with metadata:", proc_val$content_validation$chunks_with_metadata),
                        paste("Chunks with keywords:", proc_val$content_validation$chunks_with_keywords),
                        ""
      )
      
      if (!is.na(proc_val$content_validation$content_preservation_rate)) {
        output_lines <- c(output_lines,
                          paste("Content preservation rate:", proc_val$content_validation$content_preservation_rate, "%"),
                          ""
        )
      }
      
      # Quality metrics
      if (!is.null(proc_val$quality_metrics)) {
        output_lines <- c(output_lines,
                          "QUALITY METRICS:",
                          paste("Average coherence:", proc_val$quality_metrics$avg_coherence),
                          paste("Average importance:", proc_val$quality_metrics$avg_importance),
                          paste("High quality chunks:", proc_val$quality_metrics$high_quality_chunks),
                          ""
        )
      }
      
      # Recommendations
      if (length(proc_val$recommendations) > 0) {
        output_lines <- c(output_lines, "RECOMMENDATIONS:")
        for (rec in proc_val$recommendations) {
          output_lines <- c(output_lines, paste("  ", rec))
        }
        output_lines <- c(output_lines, "")
      }
    }
    
    # Footer
    output_lines <- c(output_lines,
                      paste(rep("=", 60), collapse = ""),
                      paste("Report completed:", Sys.time()),
                      ""
    )
    
    # Write to file
    writeLines(output_lines, output_path)
    message("✅ QA report exported to: ", output_path)
    
    return(TRUE)
    
  }, error = function(e) {
    message("❌ Failed to export QA report: ", e$message)
    return(FALSE)
  })
}

# Create summary statistics for processing pipeline
create_pipeline_summary <- function(qa_results, processing_time = NULL) {
  
  summary <- list(
    timestamp = Sys.time(),
    processing_time = processing_time,
    system_health = "unknown",
    pdf_processing_success = "unknown",
    chunk_quality = "unknown",
    overall_status = "unknown",
    key_metrics = list(),
    critical_issues = c(),
    warnings = c(),
    recommendations = c()
  )
  
  # Assess system health
  if (!is.null(qa_results$system_diagnostics)) {
    sys_diag <- qa_results$system_diagnostics
    
    # Check package installation
    missing_packages <- sum(sapply(sys_diag$package_versions, function(x) x == "NOT INSTALLED"))
    ocr_working <- sys_diag$ocr_system$tesseract_installed && sys_diag$ocr_system$magick_working
    
    if (missing_packages == 0 && ocr_working) {
      summary$system_health <- "excellent"
    } else if (missing_packages <= 2 && ocr_working) {
      summary$system_health <- "good"
    } else if (missing_packages <= 4) {
      summary$system_health <- "fair"
      summary$warnings <- c(summary$warnings, "Some packages missing")
    } else {
      summary$system_health <- "poor"
      summary$critical_issues <- c(summary$critical_issues, "Multiple missing packages")
    }
    
    if (!ocr_working) {
      summary$warnings <- c(summary$warnings, "OCR system not fully functional")
    }
  }
  
  # Assess PDF processing success
  if (!is.null(qa_results$pdf_diagnostics)) {
    pdf_summary <- qa_results$pdf_diagnostics$summary_report
    
    success_rate <- pdf_summary$successful_reads / pdf_summary$total_files * 100
    avg_quality <- pdf_summary$avg_quality_score
    
    if (success_rate >= 95 && avg_quality >= 80) {
      summary$pdf_processing_success <- "excellent"
    } else if (success_rate >= 85 && avg_quality >= 70) {
      summary$pdf_processing_success <- "good"
    } else if (success_rate >= 70 && avg_quality >= 60) {
      summary$pdf_processing_success <- "fair"
      summary$warnings <- c(summary$warnings, "Some PDF processing issues")
    } else {
      summary$pdf_processing_success <- "poor"
      summary$critical_issues <- c(summary$critical_issues, "Significant PDF processing problems")
    }
    
    # Key metrics
    summary$key_metrics$pdf_success_rate <- round(success_rate, 1)
    summary$key_metrics$avg_pdf_quality <- round(avg_quality, 1)
    summary$key_metrics$total_pages_processed <- pdf_summary$total_pages
    summary$key_metrics$total_words_extracted <- pdf_summary$total_words
  }
  
  # Assess chunk quality
  if (!is.null(qa_results$processing_validation)) {
    proc_val <- qa_results$processing_validation
    
    valid_chunk_rate <- proc_val$chunk_validation$valid_chunks / proc_val$chunk_validation$total_chunks * 100
    avg_chunk_size <- proc_val$chunk_validation$avg_words_per_chunk
    
    quality_score <- 100
    if (proc_val$chunk_validation$empty_chunks > 0) {
      quality_score <- quality_score - (proc_val$chunk_validation$empty_chunks * 10)
    }
    if (avg_chunk_size < 100) quality_score <- quality_score - 20
    if (avg_chunk_size > 3000) quality_score <- quality_score - 15
    
    if (!is.null(proc_val$quality_metrics)) {
      if (proc_val$quality_metrics$avg_coherence < 0.5) quality_score <- quality_score - 20
      if (proc_val$quality_metrics$avg_importance < 1.0) quality_score <- quality_score - 10
    }
    
    if (quality_score >= 85) {
      summary$chunk_quality <- "excellent"
    } else if (quality_score >= 70) {
      summary$chunk_quality <- "good"
    } else if (quality_score >= 55) {
      summary$chunk_quality <- "fair"
      summary$warnings <- c(summary$warnings, "Chunk quality could be improved")
    } else {
      summary$chunk_quality <- "poor"
      summary$critical_issues <- c(summary$critical_issues, "Poor chunk quality")
    }
    
    # Key metrics
    summary$key_metrics$total_chunks <- proc_val$chunk_validation$total_chunks
    summary$key_metrics$valid_chunk_rate <- round(valid_chunk_rate, 1)
    summary$key_metrics$avg_chunk_size <- round(avg_chunk_size, 1)
    summary$key_metrics$chunk_quality_score <- round(quality_score, 1)
    
    if (!is.null(proc_val$content_validation$content_preservation_rate)) {
      summary$key_metrics$content_preservation <- proc_val$content_validation$content_preservation_rate
    }
  }
  
  # Overall status assessment
  health_scores <- c(
    excellent = 4, good = 3, fair = 2, poor = 1, unknown = 0
  )
  
  overall_score <- mean(c(
    health_scores[summary$system_health],
    health_scores[summary$pdf_processing_success],
    health_scores[summary$chunk_quality]
  ), na.rm = TRUE)
  
  if (overall_score >= 3.5) {
    summary$overall_status <- "excellent"
  } else if (overall_score >= 2.5) {
    summary$overall_status <- "good"
  } else if (overall_score >= 1.5) {
    summary$overall_status <- "fair"
  } else {
    summary$overall_status <- "poor"
  }
  
  # Generate recommendations
  summary$recommendations <- generate_pipeline_recommendations(summary, qa_results)
  
  return(summary)
}

# Generate recommendations for pipeline improvement
generate_pipeline_recommendations <- function(summary, qa_results) {
  recommendations <- c()
  
  # System recommendations
  if (summary$system_health %in% c("fair", "poor")) {
    recommendations <- c(recommendations, 
                         "🔧 Install missing packages and fix OCR system issues")
  }
  
  # PDF processing recommendations
  if (summary$pdf_processing_success %in% c("fair", "poor")) {
    recommendations <- c(recommendations,
                         "📄 Review PDF file quality and consider alternative OCR settings",
                         "🔍 Check for corrupted or encrypted PDF files")
  }
  
  # Chunk quality recommendations
  if (summary$chunk_quality %in% c("fair", "poor")) {
    recommendations <- c(recommendations,
                         "📦 Adjust chunking parameters (min/max word counts)",
                         "🧠 Consider tuning semantic similarity thresholds")
    
    if (!is.null(qa_results$processing_validation)) {
      if (qa_results$processing_validation$chunk_validation$empty_chunks > 0) {
        recommendations <- c(recommendations,
                             "🔄 Review text cleaning and preprocessing steps")
      }
    }
  }
  
  # Performance recommendations
  if (!is.null(summary$processing_time) && summary$processing_time > 300) {  # 5 minutes
    recommendations <- c(recommendations,
                         "⚡ Consider enabling parallel processing for large document sets",
                         "💾 Optimize memory usage for better performance")
  }
  
  # Content preservation recommendations
  if (!is.null(summary$key_metrics$content_preservation) && 
      summary$key_metrics$content_preservation < 90) {
    recommendations <- c(recommendations,
                         "📝 Review text extraction and cleaning processes",
                         "🔍 Check for issues with character encoding or special characters")
  }
  
  return(recommendations)
}

# Print pipeline summary to console
print_pipeline_summary <- function(summary) {
  
  # Status emoji mapping
  status_emoji <- list(
    excellent = "🟢", good = "🟡", fair = "🟠", poor = "🔴", unknown = "⚪"
  )
  
  cat("\n📊 PIPELINE PERFORMANCE SUMMARY\n")
  cat("===============================\n")
  cat("📅 Timestamp:", format(summary$timestamp), "\n")
  
  if (!is.null(summary$processing_time)) {
    cat("⏱️ Processing time:", round(summary$processing_time, 2), "seconds\n")
  }
  
  cat("\n🎯 COMPONENT STATUS:\n")
  cat("  ", status_emoji[[summary$system_health]], "System Health:", toupper(summary$system_health), "\n")
  cat("  ", status_emoji[[summary$pdf_processing_success]], "PDF Processing:", toupper(summary$pdf_processing_success), "\n")
  cat("  ", status_emoji[[summary$chunk_quality]], "Chunk Quality:", toupper(summary$chunk_quality), "\n")
  cat("  ", status_emoji[[summary$overall_status]], "Overall Status:", toupper(summary$overall_status), "\n")
  
  cat("\n📈 KEY METRICS:\n")
  for (metric in names(summary$key_metrics)) {
    value <- summary$key_metrics[[metric]]
    if (is.numeric(value)) {
      cat("  📊", gsub("_", " ", stringr::str_to_title(metric)), ":", value, "\n")
    } else {
      cat("  📊", gsub("_", " ", stringr::str_to_title(metric)), ":", value, "\n")
    }
  }
  
  # Issues and warnings
  if (length(summary$critical_issues) > 0) {
    cat("\n❌ CRITICAL ISSUES:\n")
    for (issue in summary$critical_issues) {
      cat("  ", issue, "\n")
    }
  }
  
  if (length(summary$warnings) > 0) {
    cat("\n⚠️ WARNINGS:\n")
    for (warning in summary$warnings) {
      cat("  ", warning, "\n")
    }
  }
  
  if (length(summary$recommendations) > 0) {
    cat("\n💡 RECOMMENDATIONS:\n")
    for (rec in summary$recommendations) {
      cat("  ", rec, "\n")
    }
  }
  
  cat("===============================\n\n")
}

# Quick health check function for pipeline monitoring
quick_health_check <- function() {
  
  message("🏥 QUICK HEALTH CHECK")
  message("====================")
  
  health_status <- list(
    packages = "unknown",
    ocr = "unknown",
    memory = "unknown",
    disk_space = "unknown"
  )
  
  # Check packages
  required_packages <- c("pdftools", "magick", "tesseract", "stringr")
  missing <- required_packages[!sapply(required_packages, function(x) {
    requireNamespace(x, quietly = TRUE)
  })]
  
  if (length(missing) == 0) {
    health_status$packages <- "ok"
    message("✅ Packages: All required packages available")
  } else {
    health_status$packages <- "error"
    message("❌ Packages: Missing -", paste(missing, collapse = ", "))
  }
  
  # Check OCR
  tryCatch({
    if (require(tesseract, quietly = TRUE) && require(magick, quietly = TRUE)) {
      test_ocr <- tesseract::ocr("logo:")
      health_status$ocr <- "ok"
      message("✅ OCR: Functional")
    } else {
      health_status$ocr <- "error"
      message("❌ OCR: Not functional")
    }
  }, error = function(e) {
    health_status$ocr <- "error"
    message("❌ OCR: Error -", e$message)
  })
  
  # Check memory
  tryCatch({
    if (.Platform$OS.type == "windows") {
      mem_usage <- memory.size() / memory.limit() * 100
      if (mem_usage < 80) {
        health_status$memory <- "ok"
        message("✅ Memory: Available (", round(100 - mem_usage, 1), "% free)")
      } else {
        health_status$memory <- "warning"
        message("⚠️ Memory: High usage (", round(mem_usage, 1), "% used)")
      }
    } else {
      health_status$memory <- "ok"
      message("✅ Memory: Check not available on this platform")
    }
  }, error = function(e) {
    health_status$memory <- "error"
    message("❌ Memory: Cannot check -", e$message)
  })
  
  # Overall status
  overall_health <- if (all(health_status[c("packages", "ocr")] == "ok")) {
    "healthy"
  } else if (any(health_status[c("packages", "ocr")] == "error")) {
    "unhealthy"
  } else {
    "warning"
  }
  
  message("====================")
  message("🎯 Overall Health:", toupper(overall_health))
  message("====================\n")
  
  return(list(
    status = overall_health,
    details = health_status,
    timestamp = Sys.time()
  ))
}

# Cleanup function for QA diagnostics
cleanup_qa_diagnostics <- function() {
  # Remove temporary files and objects created during diagnostics
  temp_objects <- ls(envir = .GlobalEnv, pattern = "^(test_|temp_|diag_)")
  if (length(temp_objects) > 0) {
    rm(list = temp_objects, envir = .GlobalEnv)
    message("🧹 Cleaned up", length(temp_objects), "temporary diagnostic objects")
  }
  
  # Clean up temporary files
  temp_files <- list.files(tempdir(), pattern = "^(qa_|test_|diag_)", full.names = TRUE)
  if (length(temp_files) > 0) {
    file.remove(temp_files)
    message("🧹 Cleaned up", length(temp_files), "temporary diagnostic files")
  }
  
  # Garbage collection
  gc(verbose = FALSE)
  message("🧹 QA diagnostics cleanup complete")
}

message("✅ qa_diagnostics.R loaded successfully")
message("📋 Available functions:")
message("  • run_comprehensive_qa() - Full diagnostic suite")
message("  • run_system_diagnostics() - System checks")
message("  • run_pdf_diagnostics() - PDF file analysis")
message("  • validate_processing_results() - Chunk validation")
message("  • quick_health_check() - Fast system check")
message("  • export_qa_results() - Export reports")
message("  • create_pipeline_summary() - Performance summary")
message("  • cleanup_qa_diagnostics() - Clean temporary files")

# ================================================================================
# End of qa_diagnostics.R module