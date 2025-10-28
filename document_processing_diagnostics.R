# File: document_processing_diagnostics.R
# Author: John Bartos | Date: 2025-09-06
# Role: End-to-end diagnostics and failure analysis for the PDF → OCR → chunking pipeline; computes roll-ups, tier usage,
#       root causes, word-drop analysis, and optionally writes a human-readable report.

# Public API
# - run_complete_diagnostics(pdf_files, pdf_results, all_chunks, CONFIG = NULL, export_report = TRUE, output_dir = "."): Runs the full diagnostic flow (summary → failures → word-drop → recommendations) and optionally exports a report.
# - generate_document_processing_report(pdf_files, pdf_results, all_chunks, CONFIG = NULL): Produces OCR/chunking summaries, tier statistics, and failure lists.
# - analyze_detailed_failures(pdf_files, pdf_results, all_chunks, failed_ocr_docs, failed_chunking_docs, CONFIG = NULL): Performs deep per-document OCR/chunking failure analysis with display helpers.
# - quick_chunking_diagnosis(failed_doc, pdf_results, CONFIG = NULL): Gives a concise diagnosis and recommendations for a single chunking failure.
# - analyze_word_drop_rates(pdf_results, all_chunks, threshold_percent = 15): Calculates per-document word retention vs original OCR text and flags high drop.
# - generate_recommendations(failure_analysis): Converts failure patterns and health checks into actionable next steps.
# - export_diagnostic_report(report, failure_analysis = NULL, output_dir = ".", word_drop_results = NULL, timestamp = TRUE): Writes a plain-text diagnostic report and returns the file path.

# Validation
# - perform_pipeline_health_check(CONFIG): Verifies availability of critical functions and presence of key CONFIG settings.
# - extract_chunking_error_reason(all_chunks, doc_name): Retrieves a stored processing error for a document from chunk attributes.

# Structure Builders
# - analyze_tier_statistics(pdf_results, CONFIG): Aggregates three-tier OCR counts and totals (gated by CONFIG$three_tier_ocr_enabled).
# - analyze_chunk_sources(all_chunks): Maps chunks to source documents and returns per-document chunk counts.
# - analyze_extracted_text(text_pages): Summarizes characters/words/pages and extracts a sample for display.
# - extract_ocr_processing_details(result): Normalizes OCR processing_info into a concise details list.
# - get_file_diagnostics(file_path): Builds a file info object (size/time) and, if available, basic PDF info.
# - analyze_detailed_failures(...): Returns a structured failure_analysis with OCR/Chunking breakdown and pipeline health.
# - generate_document_processing_report(...): Returns a structured report with summary, analyses, tier stats, and failures.
# - analyze_word_drop_rates(...): Returns WordDropResults with analyses, high_drop_docs, and thresholds.

# Helpers
# - extract_tier_information(result): Resolves tier from processing_info (selected_tier|tier|tier_used) with "unknown" fallback.
# - check_ocr_usage(result): Detects if OCR pages were used vs text extraction only.
# - extract_source_file_from_chunk(chunk): Finds the source filename from document_metadata/metadata/direct field.
# - get_chunking_thresholds(CONFIG): Reads the minimum paragraph length used for chunking decisions.
# - determine_chunking_failure_reasons(analysis, result): Infers likely failure causes (insufficient text/quality/memory/error).
# - display_tier_statistics(tier_stats): Prints tier distribution and percentages.
# - analyze_single_ocr_failure(doc, pdf_files, pdf_results): Collects OCR error details and file diagnostics.
# - display_ocr_failure_details(details): Prints a human-readable view of an OCR failure.
# - analyze_single_chunking_failure(doc, pdf_results, all_chunks, CONFIG): Builds a detailed analysis object for a chunking failure.
# - display_chunking_failure_details(details): Prints a human-readable view of a chunking failure.
# - display_pipeline_health(health): Prints critical function presence, config coverage, and memory monitoring status.
# - quick_chunking_diagnosis(...): Fast-path helper that reports thresholds and immediate recommendations.
# - `%||%`: Null-coalescing operator for safe defaults.
# - `%R%`: String concatenation helper using paste0.
# - process_documents (external): Core pipeline processor used elsewhere; existence checked for health.
# - create_chunks (external): Chunking engine used elsewhere; existence checked for health.
# - enhanced_pdf_read (external): PDF read helper used elsewhere; existence checked for health.
# - process_pdf_with_three_tier_ocr (external): OCR runner used elsewhere; existence checked for health.
# - get_three_tier_ocr_config (external): OCR tier config provider used elsewhere; existence checked for health.

# Config Keys (consumed)
# - three_tier_ocr_enabled: Enables tier statistics in analyze_tier_statistics.
# - min_paragraph_length (default 100): Minimum characters gate for chunking/diagnosis thresholds.
# - max_chunk_words, logical_chunking, target_tokens, output_format: Read during pipeline health checks (presence/value only).

# Types
# - PdfResult* = { success*:bool, text*:[string], processing_info?:{ selected_tier?|tier?|tier_used?, final_word_count?, error?,
#                   processing_type?, error_details?, error_class?, ocr_pages?, quality_sufficient?, improvement_ratio? } }.
# - Chunk* = { word_count?|metadata$word_count?, metadata$source_file?|document_metadata$source_file?, document_metadata? }.
# - Report* = { summary*, ocr_analysis*, chunking_analysis*, tier_statistics*, failed_documents* }.
# - FailureAnalysis* = { ocr_failures*, chunking_failures*, pipeline_health* }.
# - WordDropResults* = { analyses*: { <doc>: { original_words*, retained_words*, dropped_words*, drop_percentage*, flag_high_drop* } },
#                        high_drop_docs*:[string], threshold_used*, total_analyzed* }.
# - TierStats* = { enabled*:bool, counts?:{ lightning*, standard*, intensive*, unknown* }, total?:int, message?:string }.

# Invariants / Contracts
# - OCR success/failure is derived from pdf_results[[doc]]$success and chunking success from chunk source mapping.
# - Source mapping prefers document_metadata$source_file, then metadata$source_file, else document is treated as unchunked.
# - Tier statistics only count successful results; unknown tiers are bucketed explicitly.

# Strategy Decision
# - failed_chunking_docs := OCR-successful docs \ documents-with-chunks; overall success rate := |docs-with-chunks| / |pdf_files|.
# - Tier stats emitted iff CONFIG$three_tier_ocr_enabled is TRUE; otherwise a disabled message is returned.
# - Word-drop flags documents where drop_percentage > threshold_percent (default 15–20% as provided by callsite).

# Error Model
# - Fails soft via message() and tryCatch; functions return structured lists or NULL (e.g., export_diagnostic_report) on error; no stop() on normal paths.

# Thread-safety
# - Pure read-only analysis on inputs; file export writes a single .txt and is not atomic across concurrent calls to the same output_dir.

# Deps
# - R packages: base, utils; optional pdftools (for pdf_info in get_file_diagnostics).
# - External functions referenced (existence-checked): process_documents, create_chunks, enhanced_pdf_read, process_pdf_with_three_tier_ocr, get_three_tier_ocr_config.

# Example
# - diagnostics <- run_complete_diagnostics(pdf_files, pdf_results, all_chunks, CONFIG, export_report = TRUE, output_dir = "reports")
# - diagnostics$main_report$summary; diagnostics$recommendations

# Non-goals
# - Does not perform OCR, chunking, or JSON export; does not mutate inputs or manage parallelism; focuses solely on analysis/reporting.
# ===============================================================================

# ---- NULL COALESCING OPERATOR ----
`%||%` <- function(x, y) if (is.null(x)) y else x

`%R%` <- function(x, y) paste0(x, y)

# ---- MAIN COMPREHENSIVE DOCUMENT PROCESSING SUMMARY ----
#' Generate comprehensive document processing report
#' @param pdf_files Vector of original PDF file paths
#' @param pdf_results Results from OCR processing pipeline
#' @param all_chunks List of generated chunks
#' @param CONFIG Configuration object
#' @return List with detailed analysis results
generate_document_processing_report <- function(pdf_files, pdf_results, all_chunks, CONFIG = NULL) {
  
  message("\n📊 DETAILED DOCUMENT PROCESSING REPORT")
  message("==========================================")
  
  # Initialize tracking variables
  ocr_processed_docs <- character(0)
  chunked_docs <- character(0)
  failed_ocr_docs <- character(0)
  failed_chunking_docs <- character(0)
  total_docs_found <- length(pdf_files)
  
  # Initialize result object
  report <- list(
    summary = list(),
    ocr_analysis = list(),
    chunking_analysis = list(),
    tier_statistics = list(),
    failed_documents = list()
  )
  
  # STEP 1: Analyze OCR Processing Results
  message("\n🔍 OCR PROCESSING ANALYSIS:")
  if (exists("pdf_results", envir = parent.frame()) && length(pdf_results) > 0) {
    
    ocr_details <- list()
    
    for (doc_name in names(pdf_results)) {
      result <- pdf_results[[doc_name]]
      
      if (result$success) {
        # Document successfully processed through OCR pipeline
        ocr_processed_docs <- c(ocr_processed_docs, doc_name)
        
        # Extract tier information for reporting
        tier_used <- extract_tier_information(result)
        
        # Check if OCR was actually used (vs just text extraction)
        ocr_actually_used <- check_ocr_usage(result)
        
        message("  ✅ ", doc_name)
        message("     📊 Tier: ", tier_used)
        message("     🔍 OCR Used: ", if(ocr_actually_used) "Yes" else "Text extraction only")
        if (!is.null(result$processing_info$final_word_count)) {
          message("     📝 Words extracted: ", result$processing_info$final_word_count)
        }
        
        # Store details for report
        ocr_details[[doc_name]] <- list(
          tier = tier_used,
          ocr_used = ocr_actually_used,
          word_count = result$processing_info$final_word_count %||% 0,
          success = TRUE
        )
        
      } else {
        # Document failed OCR processing
        failed_ocr_docs <- c(failed_ocr_docs, doc_name)
        error_msg <- result$error %||% "Unknown error"
        message("  ❌ ", doc_name, " - FAILED OCR")
        message("     🚨 Error: ", error_msg)
        
        # Store failure details
        ocr_details[[doc_name]] <- list(
          error = error_msg,
          success = FALSE
        )
      }
    }
    
    message("\n📈 OCR SUMMARY:")
    message("  📄 Total documents found: ", total_docs_found)
    message("  ✅ Successfully processed through OCR: ", length(ocr_processed_docs))
    message("  ❌ Failed OCR processing: ", length(failed_ocr_docs))
    
    # Store OCR analysis
    report$ocr_analysis <- list(
      successful_docs = ocr_processed_docs,
      failed_docs = failed_ocr_docs,
      details = ocr_details,
      success_rate = round(length(ocr_processed_docs) / total_docs_found * 100, 1)
    )
    
  } else {
    message("  ⚠️ No OCR processing results available")
    report$ocr_analysis <- list(error = "No OCR results available")
  }
  
  # STEP 2: Analyze Chunking Results
  message("\n📦 CHUNKING ANALYSIS:")
  if (exists("all_chunks", envir = parent.frame()) && length(all_chunks) > 0) {
    
    # Extract source documents from chunks
    chunk_analysis <- analyze_chunk_sources(all_chunks)
    chunked_docs <- chunk_analysis$unique_docs
    chunk_details <- chunk_analysis$details
    
    # Identify documents that passed OCR but failed chunking
    failed_chunking_docs <- setdiff(basename(names(pdf_results)[sapply(pdf_results, function(x) x$success)]), 
                                    chunked_docs)
    
    message("  📦 Total chunks created: ", length(all_chunks))
    message("  📄 Documents that produced chunks: ", length(chunked_docs))
    message("  ⚠️ Documents that passed OCR but failed chunking: ", length(failed_chunking_docs))
    
    # Report which documents produced chunks
    if (length(chunked_docs) > 0) {
      message("\n  ✅ SUCCESSFULLY CHUNKED DOCUMENTS:")
      
      # Count chunks per document
      for (doc in chunked_docs) {
        chunk_count <- chunk_details[[doc]]$chunk_count %||% 0
        message("    📄 ", doc, " → ", chunk_count, " chunks")
      }
    }
    
    # Report documents that failed chunking
    if (length(failed_chunking_docs) > 0) {
      message("\n  ❌ FAILED CHUNKING (passed OCR but no chunks created):")
      for (doc in failed_chunking_docs) {
        message("    📄 ", doc, " - No chunks produced")
        
        # Try to find the reason from processing stats
        error_reason <- extract_chunking_error_reason(all_chunks, doc)
        if (!is.null(error_reason)) {
          message("      🚨 Reason: ", error_reason)
        }
      }
    }
    
    # Store chunking analysis
    report$chunking_analysis <- list(
      successful_docs = chunked_docs,
      failed_docs = failed_chunking_docs,
      chunk_details = chunk_details,
      total_chunks = length(all_chunks),
      success_rate = round(length(chunked_docs) / total_docs_found * 100, 1)
    )
    
  } else {
    message("  ⚠️ No chunks were created from any documents")
    
    # All successfully OCR'd documents failed chunking
    if (length(ocr_processed_docs) > 0) {
      failed_chunking_docs <- ocr_processed_docs
      message("  ❌ All ", length(ocr_processed_docs), " OCR-processed documents failed chunking")
    }
    
    report$chunking_analysis <- list(
      error = "No chunks created",
      failed_docs = failed_chunking_docs
    )
  }
  
  # STEP 3: Three-Tier OCR Statistics
  tier_stats <- analyze_tier_statistics(pdf_results, CONFIG)
  message("\n⚡ THREE-TIER OCR STATISTICS:")
  display_tier_statistics(tier_stats)
  report$tier_statistics <- tier_stats
  
  # STEP 4: Final Processing Summary
  message("\n🎯 FINAL PROCESSING SUMMARY:")
  message("  📁 Total PDF files found: ", total_docs_found)
  message("  🔍 Documents processed through OCR: ", length(ocr_processed_docs), "/", total_docs_found)
  message("  📦 Documents successfully chunked: ", length(chunked_docs), "/", total_docs_found)
  message("  ❌ Documents rejected by OCR: ", length(failed_ocr_docs))
  message("  ❌ Documents rejected by chunking: ", length(failed_chunking_docs))
  
  # Calculate success rate
  if (total_docs_found > 0) {
    success_rate <- round(length(chunked_docs) / total_docs_found * 100, 1)
    message("  📊 Overall success rate: ", success_rate, "%")
  }
  
  # STEP 5: List rejected documents by name
  if (length(failed_ocr_docs) > 0) {
    message("\n❌ DOCUMENTS REJECTED BY OCR PROCESSING:")
    for (doc in failed_ocr_docs) {
      message("  📄 ", doc)
    }
  }
  
  if (length(failed_chunking_docs) > 0) {
    message("\n❌ DOCUMENTS REJECTED BY CHUNKING PROCESS:")
    for (doc in failed_chunking_docs) {
      message("  📄 ", doc)
    }
  }
  
  # Store summary
  report$summary <- list(
    total_documents = total_docs_found,
    ocr_successful = length(ocr_processed_docs),
    chunking_successful = length(chunked_docs),
    ocr_failed = length(failed_ocr_docs),
    chunking_failed = length(failed_chunking_docs),
    overall_success_rate = if(total_docs_found > 0) round(length(chunked_docs) / total_docs_found * 100, 1) else 0
  )
  
  # Store failed documents
  report$failed_documents <- list(
    ocr_failures = failed_ocr_docs,
    chunking_failures = failed_chunking_docs
  )
  
  message("\n✅ Document processing analysis complete!")
  
  return(report)
}

# ---- DETAILED FAILURE ANALYSIS FUNCTIONS ----

#' Analyze detailed failures for OCR and chunking processes
#' @param pdf_files Original PDF file paths
#' @param pdf_results OCR processing results
#' @param all_chunks Generated chunks
#' @param failed_ocr_docs Documents that failed OCR
#' @param failed_chunking_docs Documents that failed chunking
#' @param CONFIG Configuration object
#' @return Detailed failure analysis
analyze_detailed_failures <- function(pdf_files, pdf_results, all_chunks, 
                                      failed_ocr_docs, failed_chunking_docs, CONFIG = NULL) {
  
  message("\n🔍 DETAILED FAILURE ANALYSIS")
  message("========================================")
  
  failure_analysis <- list(
    ocr_failures = list(),
    chunking_failures = list(),
    pipeline_health = list()
  )
  
  # STEP 1: Detailed OCR Failure Analysis
  if (length(failed_ocr_docs) > 0) {
    message("\n❌ OCR FAILURE DETAILS:")
    
    for (doc in failed_ocr_docs) {
      message("\n  📄 DOCUMENT: ", doc)
      
      ocr_failure_details <- analyze_single_ocr_failure(doc, pdf_files, pdf_results)
      failure_analysis$ocr_failures[[doc]] <- ocr_failure_details
      
      # Display the analysis
      display_ocr_failure_details(ocr_failure_details)
    }
  }
  
  # STEP 2: Detailed Chunking Failure Analysis  
  if (length(failed_chunking_docs) > 0) {
    message("\n❌ CHUNKING FAILURE DETAILS:")
    
    for (doc in failed_chunking_docs) {
      message("\n  📄 DOCUMENT: ", doc)
      
      chunking_failure_details <- analyze_single_chunking_failure(doc, pdf_results, all_chunks, CONFIG)
      failure_analysis$chunking_failures[[doc]] <- chunking_failure_details
      
      # Display the analysis
      display_chunking_failure_details(chunking_failure_details)
    }
  }
  
  # STEP 3: Processing Pipeline Health Check
  message("\n🔍 PIPELINE HEALTH CHECK:")
  health_check <- perform_pipeline_health_check(CONFIG)
  failure_analysis$pipeline_health <- health_check
  display_pipeline_health(health_check)
  
  message("\n✅ Detailed failure analysis complete!")
  
  return(failure_analysis)
}

# ---- HELPER FUNCTIONS ----

#' Extract tier information from processing result
#' @param result Processing result object
#' @return Tier name or "unknown"
extract_tier_information <- function(result) {
  tier_used <- "unknown"
  
  if (!is.null(result$processing_info$selected_tier)) {
    tier_used <- result$processing_info$selected_tier
  } else if (!is.null(result$processing_info$tier)) {
    tier_used <- result$processing_info$tier
  } else if (!is.null(result$processing_info$tier_used)) {
    tier_used <- result$processing_info$tier_used
  }
  
  return(tier_used)
}

#' Check if OCR was actually used in processing
#' @param result Processing result object
#' @return TRUE if OCR was used, FALSE otherwise
check_ocr_usage <- function(result) {
  ocr_actually_used <- FALSE
  
  if (!is.null(result$processing_info$ocr_pages) && length(result$processing_info$ocr_pages) > 0) {
    ocr_actually_used <- TRUE
  }
  
  return(ocr_actually_used)
}

#' Analyze chunk sources to determine which documents produced chunks
#' @param all_chunks List of chunks
#' @return List with unique documents and details
analyze_chunk_sources <- function(all_chunks) {
  chunk_source_docs <- character(0)
  chunk_details <- list()
  
  for (i in seq_along(all_chunks)) {
    chunk <- all_chunks[[i]]
    
    # Try multiple locations for source file information
    source_file <- extract_source_file_from_chunk(chunk)
    
    if (!is.null(source_file)) {
      doc_name <- basename(source_file)
      chunk_source_docs <- c(chunk_source_docs, doc_name)
      
      # Count chunks per document
      if (is.null(chunk_details[[doc_name]])) {
        chunk_details[[doc_name]] <- list(chunk_count = 0)
      }
      chunk_details[[doc_name]]$chunk_count <- chunk_details[[doc_name]]$chunk_count + 1
    }
  }
  
  return(list(
    source_docs = chunk_source_docs,
    unique_docs = unique(chunk_source_docs),
    details = chunk_details
  ))
}

#' Extract source file information from a chunk
#' @param chunk Single chunk object
#' @return Source filename or NULL
extract_source_file_from_chunk <- function(chunk) {
  source_file <- NULL
  
  # Location 1: document_metadata$source_file
  if (!is.null(chunk$document_metadata$source_file)) {
    source_file <- chunk$document_metadata$source_file
  }
  
  # Location 2: metadata$source_file  
  if (is.null(source_file) && !is.null(chunk$metadata$source_file)) {
    source_file <- chunk$metadata$source_file
  }
  
  # Location 3: source_file field directly
  if (is.null(source_file) && !is.null(chunk$source_file)) {
    source_file <- chunk$source_file
  }
  
  return(source_file)
}

#' Extract chunking error reason from processing stats
#' @param all_chunks List of chunks
#' @param doc_name Document name
#' @return Error reason or NULL
extract_chunking_error_reason <- function(all_chunks, doc_name) {
  if (!is.null(attr(all_chunks, "processing_stats"))) {
    stats <- attr(all_chunks, "processing_stats")
    if (!is.null(stats$processing_errors) && doc_name %in% names(stats$processing_errors)) {
      return(stats$processing_errors[[doc_name]])
    }
  }
  return(NULL)
}

#' Analyze three-tier OCR statistics
#' @param pdf_results OCR results
#' @param CONFIG Configuration object
#' @return Tier statistics
analyze_tier_statistics <- function(pdf_results, CONFIG) {
  tier_counts <- list(lightning = 0, standard = 0, intensive = 0, unknown = 0)
  
  if (!is.null(CONFIG) && isTRUE(CONFIG$three_tier_ocr_enabled)) {
    if (length(pdf_results) > 0) {
      for (result in pdf_results) {
        if (result$success) {
          tier <- extract_tier_information(result)
          
          if (tier %in% names(tier_counts)) {
            tier_counts[[tier]] <- tier_counts[[tier]] + 1
          } else {
            tier_counts[["unknown"]] <- tier_counts[["unknown"]] + 1
          }
        }
      }
    }
    
    return(list(
      enabled = TRUE,
      counts = tier_counts,
      total = sum(unlist(tier_counts))
    ))
  } else {
    return(list(
      enabled = FALSE,
      message = "Three-tier OCR system: DISABLED"
    ))
  }
}

#' Display tier statistics
#' @param tier_stats Tier statistics object
display_tier_statistics <- function(tier_stats) {
  if (tier_stats$enabled) {
    total_processed <- tier_stats$total
    
    if (total_processed > 0) {
      counts <- tier_stats$counts
      message("  ⚡ Lightning tier: ", counts$lightning, " documents (", 
              round(counts$lightning/total_processed*100, 1), "%) - 10X faster")
      message("  ⚙️ Standard tier: ", counts$standard, " documents (", 
              round(counts$standard/total_processed*100, 1), "%) - baseline speed")
      message("  🔬 Intensive tier: ", counts$intensive, " documents (", 
              round(counts$intensive/total_processed*100, 1), "%) - highest quality")
      if (counts$unknown > 0) {
        message("  ❓ Unknown tier: ", counts$unknown, " documents")
      }
    }
  } else {
    message("  📋 Three-tier OCR system: DISABLED")
  }
}

#' Analyze single OCR failure
#' @param doc Document name
#' @param pdf_files Original PDF files
#' @param pdf_results OCR results
#' @return OCR failure analysis
analyze_single_ocr_failure <- function(doc, pdf_files, pdf_results) {
  analysis <- list(
    document = doc,
    error_details = NULL,
    file_info = NULL,
    pdf_info = NULL
  )
  
  if (doc %in% names(pdf_results)) {
    result <- pdf_results[[doc]]
    
    # Extract detailed error information
    analysis$error_details <- list(
      primary_error = result$error %||% "No error message available",
      processing_info = result$processing_info
    )
  }
  
  # Check file accessibility
  original_file <- pdf_files[basename(pdf_files) == doc]
  if (length(original_file) > 0) {
    analysis$file_info <- get_file_diagnostics(original_file[1])
  }
  
  return(analysis)
}

#' Get file diagnostics for a PDF
#' @param file_path Path to PDF file
#' @return File diagnostic information
get_file_diagnostics <- function(file_path) {
  diagnostics <- list(
    exists = file.exists(file_path),
    path = file_path
  )
  
  if (diagnostics$exists) {
    file_info <- file.info(file_path)
    diagnostics$size_mb <- round(file_info$size / (1024^2), 2)
    diagnostics$modified <- file_info$mtime
    
    # Try basic PDF info extraction
    tryCatch({
      basic_info <- pdftools::pdf_info(file_path)
      diagnostics$pdf_info <- list(
        pages = basic_info$pages,
        encrypted = basic_info$encrypted %||% "Unknown"
      )
    }, error = function(e) {
      diagnostics$pdf_error <- e$message
    })
  }
  
  return(diagnostics)
}

#' Display OCR failure details
#' @param details OCR failure analysis details
display_ocr_failure_details <- function(details) {
  if (!is.null(details$error_details)) {
    message("    🚨 Primary Error: ", details$error_details$primary_error)
    
    if (!is.null(details$error_details$processing_info)) {
      pi <- details$error_details$processing_info
      
      if (!is.null(pi$error_details)) {
        message("    🔍 Detailed Error: ", pi$error_details)
      }
      
      if (!is.null(pi$processing_type)) {
        message("    🏷️ Processing Type: ", pi$processing_type)
      }
      
      if (!is.null(pi$tier)) {
        message("    ⚡ Attempted Tier: ", pi$tier)
      }
      
      if (!is.null(pi$error_class)) {
        message("    🔧 Error Class: ", paste(pi$error_class, collapse = ", "))
      }
    }
  }
  
  if (!is.null(details$file_info)) {
    fi <- details$file_info
    
    if (fi$exists) {
      message("    📊 File Size: ", fi$size_mb, " MB")
      message("    📅 File Date: ", fi$modified)
      
      if (!is.null(fi$pdf_info)) {
        message("    📄 PDF Pages: ", fi$pdf_info$pages)
        message("    🔐 PDF Security: ", fi$pdf_info$encrypted)
      }
      
      if (!is.null(fi$pdf_error)) {
        message("    ⚠️ Cannot read PDF info: ", fi$pdf_error)
      }
    } else {
      message("    ❌ Original file not found: ", fi$path)
    }
  }
}

#' Analyze single chunking failure
#' @param doc Document name
#' @param pdf_results OCR results
#' @param all_chunks All chunks
#' @param CONFIG Configuration
#' @return Chunking failure analysis
analyze_single_chunking_failure <- function(doc, pdf_results, all_chunks, CONFIG) {
  analysis <- list(
    document = doc,
    text_analysis = NULL,
    thresholds = NULL,
    ocr_details = NULL,
    failure_reasons = list()
  )
  
  # Find the corresponding OCR result
  if (doc %in% names(pdf_results)) {
    result <- pdf_results[[doc]]
    
    # Analyze the text that was extracted
    if (!is.null(result$text)) {
      analysis$text_analysis <- analyze_extracted_text(result$text)
      analysis$ocr_details <- extract_ocr_processing_details(result)
    }
    
    # Check against chunking thresholds
    analysis$thresholds <- get_chunking_thresholds(CONFIG)
    
    # Determine failure reasons
    analysis$failure_reasons <- determine_chunking_failure_reasons(analysis, result)
  }
  
  # Check processing errors
  error_reason <- extract_chunking_error_reason(all_chunks, doc)
  if (!is.null(error_reason)) {
    analysis$processing_error <- error_reason
  }
  
  return(analysis)
}

#' Analyze extracted text content
#' @param text_pages Text pages from OCR
#' @return Text analysis results
analyze_extracted_text <- function(text_pages) {
  total_chars <- sum(nchar(text_pages))
  total_words <- sum(sapply(text_pages, function(page) {
    cleaned <- gsub("[^[:alnum:]\\s]", " ", page)
    length(strsplit(trimws(cleaned), "\\s+")[[1]])
  }))
  
  combined_text <- paste(text_pages, collapse = " ")
  sample_text <- substr(combined_text, 1, 200)
  
  return(list(
    total_characters = total_chars,
    total_words = total_words,
    pages_with_text = sum(nchar(trimws(text_pages)) > 0),
    avg_words_per_page = round(total_words / length(text_pages), 1),
    sample_text = if(nchar(sample_text) > 0) paste0('"', sample_text, '..."') else "NO TEXT FOUND"
  ))
}

#' Extract OCR processing details
#' @param result OCR result
#' @return OCR processing details
extract_ocr_processing_details <- function(result) {
  details <- list()
  
  if (!is.null(result$processing_info)) {
    pi <- result$processing_info
    
    details$processing_type <- pi$processing_type
    details$selected_tier <- pi$selected_tier
    details$final_word_count <- pi$final_word_count
    details$improvement_ratio <- pi$improvement_ratio
    details$ocr_pages <- pi$ocr_pages
    details$quality_sufficient <- pi$quality_sufficient
  }
  
  return(details)
}

#' Get chunking thresholds from CONFIG
#' @param CONFIG Configuration object
#' @return Threshold information
get_chunking_thresholds <- function(CONFIG) {
  min_length <- if(!is.null(CONFIG) && !is.null(CONFIG$min_paragraph_length)) {
    CONFIG$min_paragraph_length
  } else {
    100
  }
  
  return(list(
    min_paragraph_length = min_length
  ))
}

#' Determine reasons for chunking failure
#' @param analysis Analysis object
#' @param result OCR result
#' @return List of failure reasons
determine_chunking_failure_reasons <- function(analysis, result) {
  reasons <- list()
  
  # Reason 1: Insufficient text
  if (!is.null(analysis$text_analysis) && !is.null(analysis$thresholds)) {
    if (analysis$text_analysis$total_characters < analysis$thresholds$min_paragraph_length) {
      reasons$insufficient_text <- list(
        found = analysis$text_analysis$total_characters,
        required = analysis$thresholds$min_paragraph_length
      )
    }
  }
  
  # Reason 2: Processing error
  if (!is.null(result$processing_info$error)) {
    reasons$processing_error <- result$processing_info$error
  }
  
  # Reason 3: Poor OCR quality
  if (!is.null(result$processing_info$quality_sufficient) && !result$processing_info$quality_sufficient) {
    reasons$poor_ocr_quality <- TRUE
  }
  
  # Reason 4: Memory issues
  if (!is.null(result$processing_info$processing_type) && 
      result$processing_info$processing_type == "memory_limited") {
    reasons$memory_limitation <- TRUE
  }
  
  return(reasons)
}

#' Display chunking failure details
#' @param details Chunking failure analysis details
display_chunking_failure_details <- function(details) {
  if (!is.null(details$text_analysis)) {
    ta <- details$text_analysis
    message("    📊 Text Analysis:")
    message("      📝 Total characters: ", ta$total_characters)
    message("      📝 Total words: ", ta$total_words)
    message("      📄 Pages with text: ", ta$pages_with_text)
    message("      📈 Avg words/page: ", ta$avg_words_per_page)
    message("    📋 Text Sample: ", ta$sample_text)
  }
  
  if (!is.null(details$thresholds)) {
    message("    🎯 Chunking Thresholds:")
    message("      📏 Minimum length required: ", details$thresholds$min_paragraph_length, " characters")
    
    if (!is.null(details$text_analysis)) {
      meets_min <- details$text_analysis$total_characters >= details$thresholds$min_paragraph_length
      message("      ✅ Meets minimum: ", if(meets_min) "YES" else "NO")
    }
  }
  
  if (!is.null(details$ocr_details)) {
    message("    🔍 OCR Processing Details:")
    od <- details$ocr_details
    
    if (!is.null(od$processing_type)) {
      message("      🏷️ Processing type: ", od$processing_type)
    }
    
    if (!is.null(od$selected_tier)) {
      message("      ⚡ OCR tier used: ", od$selected_tier)
    }
    
    if (!is.null(od$final_word_count)) {
      message("      📊 Final word count: ", od$final_word_count)
    }
    
    if (!is.null(od$improvement_ratio)) {
      message("      📈 Text improvement ratio: ", round(od$improvement_ratio, 2), "x")
    }
    
    if (!is.null(od$ocr_pages) && length(od$ocr_pages) > 0) {
      message("      🔍 OCR applied to pages: ", paste(od$ocr_pages, collapse = ", "))
    }
    
    if (!is.null(od$quality_sufficient)) {
      message("      ✅ Quality sufficient: ", od$quality_sufficient)
    }
  }
  
  if (!is.null(details$processing_error)) {
    message("    🚨 Chunking Error: ", details$processing_error)
  }
  
  # Display failure reasons
  if (length(details$failure_reasons) > 0) {
    message("    🔍 Likely Failure Reasons:")
    
    if (!is.null(details$failure_reasons$insufficient_text)) {
      it <- details$failure_reasons$insufficient_text
      message("      ❌ INSUFFICIENT TEXT: Only ", it$found, " characters (need ≥", it$required, ")")
    }
    
    if (!is.null(details$failure_reasons$processing_error)) {
      message("      ❌ PROCESSING ERROR: ", details$failure_reasons$processing_error)
    }
    
    if (isTRUE(details$failure_reasons$poor_ocr_quality)) {
      message("      ❌ POOR OCR QUALITY: Text extraction quality below threshold")
    }
    
    if (isTRUE(details$failure_reasons$memory_limitation)) {
      message("      ❌ MEMORY LIMITATION: Insufficient memory to process safely")
    }
  }
}

#' Perform pipeline health check
#' @param CONFIG Configuration object
#' @return Health check results
perform_pipeline_health_check <- function(CONFIG) {
  health <- list(
    functions = list(),
    config = list(),
    memory = list()
  )
  
  # Check critical functions
  critical_functions <- c("process_documents", "create_chunks", "enhanced_pdf_read", 
                          "process_pdf_with_three_tier_ocr", "get_three_tier_ocr_config")
  
  for (func in critical_functions) {
    health$functions[[func]] <- exists(func)
  }
  
  # Check CONFIG completeness
  if (!is.null(CONFIG)) {
    critical_config <- c("min_paragraph_length", "max_chunk_words", "three_tier_ocr_enabled", 
                         "logical_chunking", "target_tokens", "output_format")
    
    for (setting in critical_config) {
      value <- CONFIG[[setting]]
      health$config[[setting]] <- list(
        exists = !is.null(value),
        value = value
      )
    }
  } else {
    health$config$error <- "CONFIG not available"
  }
  
  # Check memory status
  if (exists("monitor_memory")) {
    tryCatch({
      health$memory$monitoring_available <- TRUE
      # Could add actual memory check here
    }, error = function(e) {
      health$memory$error <- e$message
    })
  } else {
    health$memory$monitoring_available <- FALSE
  }
  
  return(health)
}

#' Display pipeline health check results
#' @param health Health check results
display_pipeline_health <- function(health) {
  # Check critical functions
  message("  🔧 Critical Functions:")
  for (func_name in names(health$functions)) {
    status <- if(health$functions[[func_name]]) "✅ Available" else "❌ Missing"
    message("    ", func_name, ": ", status)
  }
  
  # Check CONFIG completeness
  if (!is.null(health$config$error)) {
    message("  ❌ CONFIG: ", health$config$error)
  } else {
    message("  ⚙️ CONFIG Settings:")
    for (setting in names(health$config)) {
      if (setting != "error") {
        setting_info <- health$config[[setting]]
        if (setting_info$exists) {
          message("    ", setting, ": ✅ ", setting_info$value)
        } else {
          message("    ", setting, ": ❌ NULL")
        }
      }
    }
  }
  
  # Check memory status
  message("  💾 Memory Status:")
  if (health$memory$monitoring_available) {
    message("    ✅ Memory monitoring available")
  } else {
    message("    ❌ Memory monitoring not available")
  }
  
  if (!is.null(health$memory$error)) {
    message("    ⚠️ Memory error: ", health$memory$error)
  }
}

# ---- QUICK DIAGNOSIS FUNCTIONS ----

#' Quick diagnosis for single document chunking failure
#' @param failed_doc Document name that failed chunking
#' @param pdf_results OCR results
#' @param CONFIG Configuration object
#' @return Quick diagnosis results
quick_chunking_diagnosis <- function(failed_doc, pdf_results, CONFIG = NULL) {
  message("\n🚀 QUICK DIAGNOSIS FOR CHUNKING FAILURE:")
  message("📄 Analyzing: ", failed_doc)
  
  diagnosis <- list(
    document = failed_doc,
    issue_identified = FALSE,
    recommendations = list()
  )
  
  if (failed_doc %in% names(pdf_results)) {
    result <- pdf_results[[failed_doc]]
    
    # Check text content
    if (!is.null(result$text)) {
      combined_text <- paste(result$text, collapse = " ")
      char_count <- nchar(combined_text)
      word_count <- length(strsplit(trimws(combined_text), "\\s+")[[1]])
      
      message("📊 Text extracted: ", char_count, " characters, ", word_count, " words")
      
      # Check minimum threshold
      min_threshold <- if(!is.null(CONFIG)) CONFIG$min_paragraph_length %||% 100 else 100
      message("📏 Minimum required: ", min_threshold, " characters")
      message("✅ Meets minimum: ", if(char_count >= min_threshold) "YES" else "NO - THIS IS THE PROBLEM!")
      
      diagnosis$text_analysis <- list(
        characters = char_count,
        words = word_count,
        meets_threshold = char_count >= min_threshold,
        threshold = min_threshold
      )
      
      if (char_count < min_threshold) {
        diagnosis$issue_identified <- TRUE
        diagnosis$primary_issue <- "insufficient_text"
        
        message("🎯 SOLUTION: This document has too little text content.")
        message("   Either the OCR failed to extract sufficient text,")
        message("   or the document genuinely contains very little text.")
        message("   Consider lowering CONFIG$min_paragraph_length or")
        message("   using a higher OCR tier for this document.")
        
        diagnosis$recommendations <- list(
          "Lower CONFIG$min_paragraph_length",
          "Try intensive OCR tier for better text extraction",
          "Check if document is primarily images/graphics",
          "Verify OCR language settings are correct"
        )
      } else {
        # Text is sufficient, look for other issues
        if (!is.null(result$processing_info$quality_sufficient) && 
            !result$processing_info$quality_sufficient) {
          diagnosis$issue_identified <- TRUE
          diagnosis$primary_issue <- "poor_quality"
          
          message("🎯 ISSUE: Text extraction quality is poor despite sufficient quantity.")
          diagnosis$recommendations <- list(
            "Try intensive OCR tier for better quality",
            "Check OCR language settings",
            "Verify document is not corrupted"
          )
        }
      }
      
    } else {
      diagnosis$issue_identified <- TRUE
      diagnosis$primary_issue <- "no_text_extracted"
      
      message("❌ No text was extracted - OCR completely failed")
      diagnosis$recommendations <- list(
        "Check if PDF is corrupted or encrypted",
        "Try intensive OCR tier",
        "Verify file is actually a PDF",
        "Check file permissions"
      )
    }
    
    # Check for processing errors
    if (!is.null(result$processing_info$error)) {
      diagnosis$processing_error <- result$processing_info$error
      message("🚨 Processing Error: ", result$processing_info$error)
    }
    
  } else {
    diagnosis$issue_identified <- TRUE
    diagnosis$primary_issue <- "no_ocr_result"
    message("❌ No OCR result found for this document")
  }
  
  return(diagnosis)
}

#' Generate recommendations based on failure analysis
#' @param failure_analysis Complete failure analysis
#' @return List of actionable recommendations
generate_recommendations <- function(failure_analysis) {
  recommendations <- list(
    immediate_actions = list(),
    configuration_changes = list(),
    investigative_actions = list()
  )
  
  # Analyze OCR failures
  if (length(failure_analysis$ocr_failures) > 0) {
    recommendations$immediate_actions <- c(
      recommendations$immediate_actions,
      "Check file permissions and accessibility for OCR failures",
      "Verify PDF files are not corrupted or password-protected"
    )
    
    # Check for common patterns
    memory_issues <- any(sapply(failure_analysis$ocr_failures, function(x) {
      !is.null(x$error_details$processing_info$processing_type) && 
        x$error_details$processing_info$processing_type == "memory_limited"
    }))
    
    if (memory_issues) {
      recommendations$configuration_changes <- c(
        recommendations$configuration_changes,
        "Increase CONFIG$memory_limit_mb",
        "Enable batch processing with smaller batch sizes",
        "Consider processing files sequentially instead of parallel"
      )
    }
  }
  
  # Analyze chunking failures
  if (length(failure_analysis$chunking_failures) > 0) {
    insufficient_text_count <- sum(sapply(failure_analysis$chunking_failures, function(x) {
      !is.null(x$failure_reasons$insufficient_text)
    }))
    
    if (insufficient_text_count > 0) {
      recommendations$configuration_changes <- c(
        recommendations$configuration_changes,
        paste("Lower CONFIG$min_paragraph_length (currently affects", 
              insufficient_text_count, "documents)"),
        "Enable intensive OCR tier for better text extraction",
        "Consider adjusting OCR threshold parameters"
      )
    }
    
    poor_quality_count <- sum(sapply(failure_analysis$chunking_failures, function(x) {
      isTRUE(x$failure_reasons$poor_ocr_quality)
    }))
    
    if (poor_quality_count > 0) {
      recommendations$immediate_actions <- c(
        recommendations$immediate_actions,
        "Switch to intensive OCR tier for quality-critical documents",
        "Review OCR language settings"
      )
    }
  }
  
  # Pipeline health recommendations
  if (!is.null(failure_analysis$pipeline_health$functions)) {
    missing_functions <- names(failure_analysis$pipeline_health$functions)[
      !unlist(failure_analysis$pipeline_health$functions)
    ]
    
    if (length(missing_functions) > 0) {
      recommendations$immediate_actions <- c(
        recommendations$immediate_actions,
        paste("Load missing critical functions:", paste(missing_functions, collapse = ", "))
      )
    }
  }
  
  return(recommendations)
}

#' Analyze word drop rates across documents
#' @param pdf_results List of PDF processing results
#' @param all_chunks List of all chunks created
#' @param threshold_percent Threshold for flagging high word drop 
#' @return List with word drop analysis
analyze_word_drop_rates <- function(pdf_results, all_chunks, threshold_percent = 15) {
  message("📊 Analyzing word drop rates across documents...")
  
  word_drop_analysis <- list()
  high_drop_documents <- character()
  
  doc_names <- names(pdf_results)
  if (is.null(doc_names)) doc_names <- character()
  
  for (doc_name in doc_names) {
    result <- pdf_results[[doc_name]]
    
    if (isTRUE(result$success) && !is.null(result$text)) {
      original_text <- paste(result$text, collapse = " ")
      original_words <- length(strsplit(original_text, "\\s+")[[1]])
      
      doc_chunks <- all_chunks[sapply(all_chunks, function(chunk) {
        source_file <- chunk$metadata$source_file %||% chunk$document_metadata$source_file %||% ""
        if (length(source_file) > 1) source_file <- source_file[1]
        if (!is.na(source_file) && nzchar(source_file)) basename(source_file) == doc_name else FALSE
      })]
      
      chunk_words <- tryCatch({
        if (length(doc_chunks) == 0) {
          message("  ⚠️ No chunks found for document: ", doc_name)
          0
        } else {
          total_words <- 0
          for (i in seq_along(doc_chunks)) {
            wc <- doc_chunks[[i]]$word_count %||% doc_chunks[[i]]$metadata$word_count %||% 0
            if (is.list(wc)) wc <- unlist(wc, use.names = FALSE)
            if (length(wc) > 1) wc <- wc[1]
            wc <- suppressWarnings(as.numeric(wc))
            if (is.na(wc) || is.null(wc)) wc <- 0
            total_words <- total_words + wc
          }
          total_words
        }
      }, error = function(e) {
        message("  🚨 ERROR in chunk_words calculation for ", doc_name, ": ", e$message)
        0
      })
      
      if (original_words > 0) {
        words_retained   <- chunk_words
        words_dropped    <- original_words - words_retained
        drop_percentage  <- round((words_dropped / original_words) * 100, 1)
        
        word_drop_analysis[[doc_name]] <- list(
          original_words  = original_words,
          retained_words  = words_retained,
          dropped_words   = words_dropped,
          drop_percentage = drop_percentage,
          flag_high_drop  = drop_percentage > threshold_percent
        )
        
        if (drop_percentage > threshold_percent) {
          high_drop_documents <- c(high_drop_documents, doc_name)
        }
      }
    }
  }
  
  res <- list(
    analyses       = word_drop_analysis,
    high_drop_docs = high_drop_documents,
    threshold_used = threshold_percent,
    total_analyzed = length(word_drop_analysis)
  )
  class(res) <- c("word_drop_results", class(res))
  return(res)
}

# ---- EXPORT FUNCTIONS ----

#' Export detailed report to file
#' @param report Complete processing report
#' @param failure_analysis Detailed failure analysis
#' @param output_dir Output directory
#' @param timestamp Include timestamp in filename
#' @return Path to exported file
export_diagnostic_report <- function(report, failure_analysis = NULL, 
                                     output_dir = ".", word_drop_results = NULL, timestamp = TRUE) {
  
  # Create filename
  base_name <- "document_processing_diagnostic_report"
  if (timestamp) {
    time_stamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
    filename <- paste0(base_name, "_", time_stamp, ".txt")
  } else {
    filename <- paste0(base_name, ".txt")
  }
  
  filepath <- file.path(output_dir, filename)
  
  # Create report content
  tryCatch({
    sink(filepath)
    
    on.exit({ if (sink.number() > 0) sink() }, add = TRUE)
    
    cat("DOCUMENT PROCESSING DIAGNOSTIC REPORT\n")
    cat("=====================================\n")
    cat("Generated:", format(Sys.time()), "\n\n")
    
    # Summary section
    cat("SUMMARY\n")
    cat("-------\n")
    cat("Total documents:", report$summary$total_documents, "\n")
    cat("OCR successful:", report$summary$ocr_successful, "\n")
    cat("Chunking successful:", report$summary$chunking_successful, "\n")
    cat("Overall success rate:", report$summary$overall_success_rate, "%\n\n")
    
    # Failed documents
    if (length(report$failed_documents$ocr_failures) > 0) {
      cat("OCR FAILURES\n")
      cat("------------\n")
      for (doc in report$failed_documents$ocr_failures) {
        cat("-", doc, "\n")
      }
      cat("\n")
    }
    
    if (length(report$failed_documents$chunking_failures) > 0) {
      cat("CHUNKING FAILURES\n")
      cat("-----------------\n")
      for (doc in report$failed_documents$chunking_failures) {
        cat("-", doc, "\n")
      }
      cat("\n")
    }
    
    # Tier statistics
    if (!is.null(report$tier_statistics) && report$tier_statistics$enabled) {
      cat("TIER USAGE STATISTICS\n")
      cat("--------------------\n")
      counts <- report$tier_statistics$counts
      total <- report$tier_statistics$total
      
      if (total > 0) {
        cat("Lightning tier:", counts$lightning, "(", round(counts$lightning/total*100, 1), "%)\n")
        cat("Standard tier:", counts$standard, "(", round(counts$standard/total*100, 1), "%)\n")
        cat("Intensive tier:", counts$intensive, "(", round(counts$intensive/total*100, 1), "%)\n")
        cat("Unknown tier:", counts$unknown, "(", round(counts$unknown/total*100, 1), "%)\n")
      }
      cat("\n")
    }
    # Word drop analysis
    # Word drop analysis (robust)
    if (!is.null(word_drop_results)) {
      
      if (!is.list(word_drop_results)) {
        message("⚠️ word_drop_results is not a list (type = ", typeof(word_drop_results), "); skipping word-drop section.")
      } else {
        cat("WORD DROP ANALYSIS\n")
        cat("==================\n")
        
        thr <- if (!is.null(word_drop_results$threshold_used)) word_drop_results$threshold_used else NA_real_
        cat("Threshold:", thr, "%\n")
        cat("High drop documents (>", thr, "%):\n")
        
        hi <- word_drop_results$high_drop_docs
        if (!is.vector(hi) || is.null(hi)) hi <- character()
        
        if (length(hi) > 0) {
          # Prefer names lookup; guard 'analyses' exists and is a list
          analyses <- if (is.list(word_drop_results$analyses)) word_drop_results$analyses else list()
          
          for (doc in hi) {
            if (doc %in% names(analyses)) {
              analysis <- analyses[[doc]]
              if (is.list(analysis) &&
                  !is.null(analysis$drop_percentage) &&
                  !is.null(analysis$dropped_words) &&
                  !is.null(analysis$original_words)) {
                cat("- ", doc, " (", analysis$drop_percentage, "% drop, ",
                    analysis$dropped_words, "/", analysis$original_words, " words)\n", sep = "")
              } else {
                cat("- ", doc, " (analysis data incomplete)\n")
              }
            } else {
              cat("- ", doc, " (no analysis data)\n")
            }
          }
        } else {
          cat("No documents exceed the ", thr, "% threshold\n")
        }
        cat("\n")
      }
    }
    
    # Detailed failure analysis if provided
    if (!is.null(failure_analysis)) {
      cat("DETAILED FAILURE ANALYSIS\n")
      cat("=========================\n\n")
      
      # OCR failure details
      if (length(failure_analysis$ocr_failures) > 0) {
        cat("OCR FAILURE DETAILS\n")
        cat("-------------------\n")
        for (doc_name in names(failure_analysis$ocr_failures)) {
          details <- failure_analysis$ocr_failures[[doc_name]]
          cat("\nDocument:", doc_name, "\n")
          cat("Error:", details$error_details$primary_error, "\n")
          if (!is.null(details$file_info$size_mb)) {
            cat("File size:", details$file_info$size_mb, "MB\n")
          }
        }
        cat("\n")
      }
      
      # Chunking failure details
      if (length(failure_analysis$chunking_failures) > 0) {
        cat("CHUNKING FAILURE DETAILS\n")
        cat("------------------------\n")
        for (doc_name in names(failure_analysis$chunking_failures)) {
          details <- failure_analysis$chunking_failures[[doc_name]]
          cat("\nDocument:", doc_name, "\n")
          
          if (!is.null(details$text_analysis)) {
            cat("Characters extracted:", details$text_analysis$total_characters, "\n")
            cat("Words extracted:", details$text_analysis$total_words, "\n")
          }
          
          if (!is.null(details$thresholds)) {
            cat("Minimum required:", details$thresholds$min_paragraph_length, "characters\n")
          }
          
          if (length(details$failure_reasons) > 0) {
            cat("Failure reasons:\n")
            for (reason_name in names(details$failure_reasons)) {
              cat("  -", reason_name, "\n")
            }
          }
        }
      }
      
      # Recommendations
      recommendations <- generate_recommendations(failure_analysis)
      if (length(recommendations$immediate_actions) > 0 || 
          length(recommendations$configuration_changes) > 0) {
        cat("\nRECOMMENDATIONS\n")
        cat("===============\n")
        
        if (length(recommendations$immediate_actions) > 0) {
          cat("\nImmediate Actions:\n")
          for (action in recommendations$immediate_actions) {
            cat("  -", action, "\n")
          }
        }
        
        if (length(recommendations$configuration_changes) > 0) {
          cat("\nConfiguration Changes:\n")
          for (change in recommendations$configuration_changes) {
            cat("  -", change, "\n")
          }
        }
      }
    }
    
    sink()
    
    message("✅ Diagnostic report exported to: ", filepath)
    return(filepath)
    
  }, error = function(e) {
    if (sink.number() > 0) sink()
    message("❌ Failed to export report: ", e$message)
    return(NULL)
  })
}

# ---- MAIN WRAPPER FUNCTIONS ----

#' Complete diagnostic analysis with export
#' @param pdf_files Original PDF files
#' @param pdf_results OCR results
#' @param all_chunks Generated chunks
#' @param CONFIG Configuration object
#' @param export_report Whether to export detailed report
#' @param output_dir Output directory for report
#' @return Complete diagnostic results
run_complete_diagnostics <- function(pdf_files, pdf_results, all_chunks, CONFIG = NULL,
                                     export_report = TRUE, output_dir = ".") {
  
  # Generate main report
  main_report <- generate_document_processing_report(pdf_files, pdf_results, all_chunks, CONFIG)
  
  # Generate detailed failure analysis
  detailed_analysis <- analyze_detailed_failures(
    pdf_files, pdf_results, all_chunks,
    main_report$failed_documents$ocr_failures,
    main_report$failed_documents$chunking_failures,
    CONFIG
  )
  
  # Quick diagnosis for single failures
  if (length(main_report$failed_documents$chunking_failures) == 1) {
    quick_diagnosis <- quick_chunking_diagnosis(
      main_report$failed_documents$chunking_failures[1], 
      pdf_results, 
      CONFIG
    )
    detailed_analysis$quick_diagnosis <- quick_diagnosis
  }
  
  # ADD WORD DROP ANALYSIS HERE:
  word_drop_results <- analyze_word_drop_rates(pdf_results, all_chunks, threshold_percent = 20)

  if (!is.list(word_drop_results)) {
    message("WARN: analyze_word_drop_rates returned type=", typeof(word_drop_results), "; coercing to NULL")
    word_drop_results <- NULL
  }
  
  # Quick diagnosis for single failures
  if (length(main_report$failed_documents$chunking_failures) == 1) {
    quick_diagnosis <- quick_chunking_diagnosis(
      main_report$failed_documents$chunking_failures[1], 
      pdf_results, 
      CONFIG
    )
    detailed_analysis$quick_diagnosis <- quick_diagnosis
  }
  # Generate recommendations
  recommendations <- generate_recommendations(detailed_analysis)
  
  # Export report if requested
  message("🔍 DEBUG: export_report = ", export_report)
  message("🔍 DEBUG: output_dir = ", output_dir)
  
  if (export_report) {
    report_file <- export_diagnostic_report(main_report, detailed_analysis, output_dir, word_drop_results)
    if (!is.null(report_file)) {
      message("\n📁 Full diagnostic report available at: ", report_file)
    } else {
      message("❌ Failed to export diagnostic report")
    }
  }
  
  # Return complete results
  return(list(
    main_report = main_report,
    detailed_analysis = detailed_analysis,
    recommendations = recommendations,
    export_file = if(export_report) report_file else NULL
  ))
}

# ---- MODULE INITIALIZATION ----
message("✅ Document Processing Diagnostics module loaded successfully")
message("🔧 Main functions:")
message("  - run_complete_diagnostics() - Complete analysis with export")
message("  - generate_document_processing_report() - Main summary report")
message("  - analyze_detailed_failures() - Detailed failure analysis")
message("  - quick_chunking_diagnosis() - Quick single document diagnosis")
message("  - export_diagnostic_report() - Export results to file")
message("📊 Usage: diagnostics <- run_complete_diagnostics(pdf_files, pdf_results, all_chunks, CONFIG)")

# Export main functions for use in other modules
.diagnostic_functions <- c(
  "run_complete_diagnostics",
  "generate_document_processing_report", 
  "analyze_detailed_failures",
  "quick_chunking_diagnosis",
  "export_diagnostic_report",
  "generate_recommendations"
)

# ================================================================================
# End of document_processing_diagnostics.R module