# File Name: pdf_reader.R
# Author: John Bartos | Date: 2025-09-06

# Role: Tier-aware PDF text extraction with selective page OCR fallback, optional spell-check, metadata enrichment, and batch/parallel execution.

# Public API
# - enhanced_pdf_read(file_path, use_ocr_fallback = TRUE, ocr_threshold_words = NULL, ocr_density = 300, ocr_language = "eng", enable_spell_check = NULL, clean_text_function = NULL, verbose = TRUE, tier_context = "standard"): Reads a PDF, selectively OCRs low-text pages with tier-aware settings, and returns text, metadata, and processing_info.
# - simple_pdf_read(file_path, use_ocr = TRUE, verbose = FALSE, tier_context = "lightning"): Convenience wrapper over enhanced_pdf_read for fast/lightning-tier reads.
# - batch_pdf_read(pdf_directory, pattern = "\\.pdf$", use_parallel = TRUE, max_cores = NULL, ...): Processes many PDFs (optionally in parallel) and returns a named list of per-file results.
# - apply_ocr_to_pages(pdf_path, page_numbers, density = 300, language = "eng", spell_check = FALSE, ..., tier_context = "standard"): OCRs specified pages and returns a named list of page OCR results.
# - process_single_page_ocr(pdf_path, page_num, density = 300, language = "eng", spell_check = FALSE): OCRs a single page and returns text, word_count, and status.
# - needs_ocr_processing_smart(pdf_file, text_extracted = NULL, confidence_threshold = 0.3, page_sample_size = 3): Heuristically determines if/where OCR is needed via sampling and density checks.

# Strategy & Control
# - enhanced_pdf_read(): Orchestrates extraction flow (normal text → OCR analysis → tier-specific OCR/normalization → stats/metadata).
# - batch_pdf_read(): Chooses parallel vs sequential execution and aggregates per-file results.
# - needs_ocr_processing_smart(): Decides full-document vs selective-page OCR vs none using sampled page signals.

# Validation
# - .check_pdf_reader_dependencies(): Verifies required/optional packages; warns or stops with actionable messages.

# Executors
# - apply_ocr_to_pages(): Iterates pages (tier-aware parallel/sequential) and applies OCR with logging.
# - process_single_page_ocr(): Converts a single PDF page to image, runs OCR, and optionally spell-checks the output.
# - perform_ocr_with_fallbacks(page_image, language = "eng"): Tries basic/enhanced/noise_reduced preprocessing and selects the best OCR result by score.

# Structure Builders
# - extract_enhanced_metadata(pdf_info_data, file_path, word_count, page_count): Assembles basic and extended metadata for downstream reporting.

# Helpers
# - `%||%`(x, y): Null-coalescing operator to apply defaults.
# - escapeRegex(string): Escapes regex metacharacters for safe replacement.
# - apply_spell_check(text, protect_technical_terms = TRUE, verbose = FALSE): Runs (optional) spell-check with protected technical terms.
# - perform_ocr_with_fallbacks(page_image, language = "eng"): See Executors section (listed here for discoverability).
# - .check_pdf_reader_dependencies(): See Validation section.
# - needs_ocr_processing(text_content, threshold_words, tier_context) (external): From OCR module; detects low-text pages.
# - perform_ocr_with_multiple_approaches(pdf_path, text_content, config, tier_context) (external): From OCR module; quality-gated OCR runner.
# - normalize_text_llm(text, verbose = FALSE) (external): From normalization module; performs LLM-grade text normalization.
# - estimate_ocr_confidence(text) (external): From OCR module; heuristic OCR confidence.
# - create_hunspell_config() (external); enhanced_spell_check(...) (external); technical_terms (external): From technical_terms.R integration.
# - get_three_tier_ocr_config() (external): Presence check for three-tier integration.

# Config Keys (consumed)
# - CONFIG$llm_text_normalization: TRUE/FALSE to enable/disable LLM-grade normalization (default TRUE here; skipped in lightning tier).

# Types
# - EnhancedReadResult* = { success*, text*: character[], metadata*, file_path*, error?, processing_info* }
# - ProcessingInfo* = { processing_type*, original_word_count*, final_word_count*, improvement_ratio*, ocr_pages?, success_metrics*, processing_time*, tier_context*, tier_optimized*, normalization_applied*, normalization_stats?, normalization_error?, normalization_skipped? }
# - SimpleReadResult* = { success*, text*?, error? }
# - PageOcrResult* = { success*, text*?, word_count*, error?, best_approach?, confidence?, spell_checked? }
# - PageOcrResults* = map<string(page_number) → PageOcrResult*>
# - BatchResults* = map<string(filename) → EnhancedReadResult*>
# - SmartOcrAnalysis* = { needs_ocr*, strategy*, target_pages*: integer[], confidence*, analysis*: { total_pages*, pages_sampled?, ocr_recommended_pages? }, recommendation*, error? }
# - Metadata* = { title*, author?, subject?, creator?, producer?, created?, modified?, pages*, filename*, filepath*, file_size_mb*, file_modified*, total_words*, avg_words_per_page*, extraction_timestamp*, r_version*, pdftools_version* }

# Invariants / Contracts
# - enhanced_pdf_read() stop()s on non-existent or non-PDF paths; successful runs always return success = TRUE with text length == pdf_info$pages.
# - Lightning tier never runs LLM normalization; selective OCR only replaces pages that improve word_count > 0.
# - export-free: functions do not mutate global state; parallel clusters are created and stopped within batch_pdf_read().

# Strategy Decision
# - If normal extraction yields many low-text pages (< ocr_threshold_words) then OCR path is taken; else text-only path.
# - If perform_ocr_with_multiple_approaches() exists then use quality-based OCR; else fall back to apply_ocr_to_pages().
# - Parallel is used in batch_pdf_read() only when parallel is available, requested, and there are >1 files; lightning tier favors sequential.

# Error Model
# - Defensive tryCatch wraps OCR, PDF I/O, and normalization; on failure returns success = FALSE and an error message string.
# - Hard validation errors (missing file/extension or missing required packages) trigger stop(); recoverable steps log and continue.

# Thread-safety
# - Functions are stateless; batch_pdf_read() may spawn parallel clusters but isolates worker state and cleans up via on.exit().

# Deps
# - Required: pdftools, magick, tesseract, stringr.
# - Optional: hunspell, stringdist, parallel.
# - Local/adjacent modules referenced (optional): OCR module (needs_ocr_processing, perform_ocr_with_multiple_approaches, estimate_ocr_confidence), normalization module (normalize_text_llm), technical_terms.R.

# Example
# - r <- enhanced_pdf_read("report.pdf", tier_context = "standard"); if (r$success) cat(length(r$text), "pages\n")
# - many <- batch_pdf_read("data/pdfs", use_parallel = TRUE, ocr_density = 300, tier_context = "intensive")
# - s <- simple_pdf_read("quick.pdf", tier_context = "lightning")

# Non-goals
# - Not a full PDF rendering/annotation engine or viewer.
# - Not a general-purpose OCR trainer/tuner; relies on Tesseract/backends.
# - Not responsible for database persistence, UI, or scheduling/queueing.

# ---- DEPENDENCIES ----
# Required: pdftools, magick, tesseract, stringr
# Optional: hunspell, stringdist, parallel
# ================================================================================

# ---- CORE PDF READING FUNCTIONS ----

#' Enhanced PDF reading with OCR fallback
#' 
#' @param file_path Path to PDF file
#' @param use_ocr_fallback Enable OCR for low-text pages (default: TRUE)
#' @param ocr_threshold_words Minimum words per page to skip OCR (default: NULL)
#' @param ocr_density DPI for OCR processing (default: 300)
#' @param ocr_language OCR language code (default: "eng")
#' @param enable_spell_check Enable spell checking for OCR text (default: NULL)
#' @param clean_text_function Function to clean extracted text (default: NULL)
#' @param verbose Enable detailed logging (default: TRUE)
#' @param tier_context Processing tier context (default: "standard")
#' 
#' @return List with success status, text, metadata, and processing info
enhanced_pdf_read <- function(file_path, 
                              use_ocr_fallback = TRUE,
                              ocr_threshold_words = NULL, 
                              ocr_density = 300,
                              ocr_language = "eng",
                              enable_spell_check = NULL,   
                              clean_text_function = NULL,
                              verbose = TRUE,
                              tier_context = "standard"
                              ) { 
  
  # Set tier-appropriate defaults
  if (is.null(ocr_threshold_words)) {
    ocr_threshold_words <- switch(tier_context,
                                  "lightning" = 15,
                                  "standard" = 50,
                                  "intensive" = 100,
                                  50)
  }
  
  if (is.null(enable_spell_check)) {
    enable_spell_check <- switch(tier_context,
                                 "lightning" = FALSE,
                                 "standard" = FALSE,
                                 "intensive" = TRUE,
                                 FALSE)
  }
  
  if (verbose) message("Processing with ", tier_context, " tier settings")
  
  # Input validation
  if (!file.exists(file_path)) {
    stop("File does not exist: ", file_path)
  }
  
  if (!grepl("\\.pdf$", file_path, ignore.case = TRUE)) {
    stop("File is not a PDF: ", file_path)
  }
  
  if (verbose) message("Reading: ", basename(file_path))
  
  tryCatch({
    # Normal text extraction
    if (verbose) message("  Attempting normal text extraction...")
    text <- pdftools::pdf_text(file_path)
    
    # Document info
    pdf_info_data <- pdftools::pdf_info(file_path)
    total_pages <- pdf_info_data$pages
    
    if (verbose) message("  Document has ", total_pages, " pages")
    
    # Analyze text quality
    page_word_counts <- sapply(text, function(p) {
      cleaned_page <- stringr::str_trim(p)
      if (nchar(cleaned_page) == 0) return(0)
      length(stringr::str_split(cleaned_page, "\\s+")[[1]])
    })
    
    total_extracted_words <- sum(page_word_counts)
    avg_words_per_page <- total_extracted_words / total_pages
    
    if (verbose) {
      message("  Normal extraction: ", total_extracted_words, " total words")
      message("  Average per page: ", round(avg_words_per_page, 1), " words")
    }
    
    # Determine document type
    is_scanned_document <- total_extracted_words < (ocr_threshold_words * total_pages * 0.1)
    low_text_pages <- which(page_word_counts < ocr_threshold_words)
    
    processing_type <- if (is_scanned_document) {
      "scanned_document"
    } else if (length(low_text_pages) > 0) {
      "mixed_document"
    } else {
      "text_document"
    }
    
    if (verbose) {
      message("  Document type: ", processing_type)
      if (processing_type == "mixed_document") {
        message("  Found ", length(low_text_pages), " low-text pages")
      }
    }
    
    # Enhanced OCR processing
    ocr_pages_processed <- c()
    original_word_count <- total_extracted_words
    
    if (use_ocr_fallback) {
      if (verbose) message("  Analyzing OCR requirements...")
      
      # OCR analysis
      if (exists("needs_ocr_processing")) {
        ocr_check <- needs_ocr_processing(text, ocr_threshold_words, tier_context)
        ocr_analysis <- list(
          needs_ocr = ocr_check$needs_ocr,
          target_pages = which(sapply(text, function(p) {
            length(strsplit(trimws(p), "\\s+")[[1]]) < ocr_threshold_words
          })),
          recommendation = ocr_check$reason
        )
      } else {
        ocr_analysis <- needs_ocr_processing_smart(file_path, text)
      }
      
      if (verbose) {
        message("  OCR Analysis: ", ocr_analysis$recommendation)
      }
      
      if (ocr_analysis$needs_ocr && length(ocr_analysis$target_pages) > 0) {
        if (verbose) message("  Applying OCR to ", length(ocr_analysis$target_pages), " pages...")
        
        # Tier-aware OCR processing
        if (exists("perform_ocr_with_multiple_approaches")) {
          ocr_config <- list(
            density = ocr_density,
            language = ocr_language,
            enable_spell_check = enable_spell_check,
            ocr_threshold_words = ocr_threshold_words,
            tier_context = tier_context
          )
          
          ocr_result <- perform_ocr_with_multiple_approaches(
            pdf_path = file_path,
            text_content = text,
            config = ocr_config,
            tier_context = tier_context
          )
          
          # Convert to expected format
          ocr_pages_processed <- list()
          if (ocr_result$success && length(ocr_result$ocr_pages) > 0) {
            for (page_num in ocr_result$ocr_pages) {
              ocr_pages_processed[[as.character(page_num)]] <- list(
                success = TRUE,
                text = ocr_result$text[page_num],
                word_count = length(strsplit(trimws(ocr_result$text[page_num]), "\\s+")[[1]])
              )
            }
          }
        } else {
          ocr_pages_processed <- apply_ocr_to_pages(
            pdf_path = file_path, 
            page_numbers = ocr_analysis$target_pages,
            density = ocr_density, 
            language = ocr_language, 
            spell_check = enable_spell_check, 
            verbose = verbose,
            use_parallel = TRUE
          )
        }
        
        # Replace pages with better OCR results
        for (page_num in ocr_analysis$target_pages) {
          if (as.character(page_num) %in% names(ocr_pages_processed)) {
            ocr_result <- ocr_pages_processed[[as.character(page_num)]]
            if (ocr_result$success && ocr_result$word_count > 0) {
              text[page_num] <- ocr_result$text
              if (verbose) {
                message("    Page ", page_num, ": ", ocr_result$word_count, " words")
              }
            }
          }
        }
      }
    }
    
    # Apply LLM-grade normalization (except for lightning tier for speed)
    llm_norm_enabled <- TRUE  # Default to enabled
    if (exists("CONFIG") && !is.null(CONFIG$llm_text_normalization)) {
      llm_norm_enabled <- CONFIG$llm_text_normalization
    }
    
    if (tier_context != "lightning" && llm_norm_enabled) {
      message("🔧 NORMALIZATION: Applying LLM-grade text normalization...")  
      
      tryCatch({
        normalization_result <- normalize_text_llm(text, verbose = FALSE)
        text <- strsplit(normalization_result$text, "\n\n")[[1]]
        
        # Add normalization stats to processing_info (will be created later)
        normalization_applied <- TRUE
        normalization_stats <- normalization_result$diagnostics
        
        if (verbose) {
          message("    Normalization: ", normalization_result$diagnostics$hyphen_fixes, 
                  " hyphen repairs, ", normalization_result$diagnostics$page_numbers_removed,
                  " page numbers removed")
        }
      }, error = function(e) {
        if (verbose) message("    Warning: Normalization failed: ", e$message)
        normalization_applied <- FALSE
        normalization_error <- e$message
      })
    } else {
      normalization_applied <- FALSE
      normalization_skipped <- "Lightning tier - skipped for speed"
    }
    
    # Calculate final statistics
    final_word_counts <- sapply(text, function(p) {
      cleaned_page <- stringr::str_trim(p)
      if (nchar(cleaned_page) == 0) return(0)
      length(stringr::str_split(cleaned_page, "\\s+")[[1]])
    })
    
    final_word_count <- sum(final_word_counts)
    improvement_ratio <- if (original_word_count > 0) {
      final_word_count / original_word_count
    } else {
      if (final_word_count > 0) Inf else 1
    }
    
    # Quality validation
    success_metrics <- list(
      "Text extracted" = final_word_count > 0,
      "Reasonable word count" = final_word_count >= (total_pages * 10),
      "OCR improvement" = if (length(ocr_pages_processed) > 0) improvement_ratio >= 1 else TRUE,
      "No excessive short pages" = sum(final_word_counts < 5) <= (total_pages * 0.5)
    )
    
    if (verbose) {
      message("  Final word count: ", final_word_count)
      message("  Improvement ratio: ", round(improvement_ratio, 2), "x")
    }
    
    # Extract metadata
    metadata <- extract_enhanced_metadata(pdf_info_data, file_path, final_word_count, total_pages)
    
    return(list(
      success = TRUE,
      text = text,
      metadata = metadata,
      file_path = file_path,
      error = NULL,
      processing_info = list(
        processing_type = processing_type,
        original_word_count = original_word_count,
        final_word_count = final_word_count,
        improvement_ratio = improvement_ratio,
        ocr_pages = if (length(ocr_pages_processed) > 0) names(ocr_pages_processed) else c(),
        success_metrics = success_metrics,
        processing_time = Sys.time(),
        tier_context = tier_context,          
        tier_optimized = TRUE,
        normalization_applied = if (exists("normalization_applied")) normalization_applied else FALSE,
        normalization_stats = if (exists("normalization_stats")) normalization_stats else NULL,
        normalization_error = if (exists("normalization_error")) normalization_error else NULL,
        normalization_skipped = if (exists("normalization_skipped")) normalization_skipped else NULL
      )
    ))
    
  }, error = function(e) {
    if (verbose) message("Error reading ", basename(file_path), ": ", e$message)
    return(list(
      success = FALSE,
      text = NULL,
      metadata = NULL,
      file_path = file_path,
      error = e$message,
      processing_info = list(
        processing_type = "failed",
        error_details = e$message
      )
    ))
  })
}

#' Apply OCR to specific pages
#' 
#' @param pdf_path Path to PDF file
#' @param page_numbers Vector of page numbers to process
#' @param density DPI for image conversion
#' @param language OCR language
#' @param spell_check Enable spell checking
#' @param verbose Enable logging
#' @param use_parallel Enable parallel processing
#' @param tier_context Processing tier context
#' 
#' @return Named list of OCR results by page number
apply_ocr_to_pages <- function(pdf_path, page_numbers, density = 300, 
                               language = "eng", spell_check = FALSE, verbose = TRUE,
                               use_parallel = FALSE, tier_context = "standard") {  
  
  if (use_parallel && verbose) {
    message("    Parallel OCR requested for ", tier_context, " tier")
  }
  
  # Lightning tier prefers sequential for speed
  if (tier_context == "lightning" && use_parallel) {
    if (verbose) message("    Lightning tier: using sequential processing for speed")
    use_parallel <- FALSE
  }
  
  ocr_results <- list()
  
  for (page_num in page_numbers) {
    if (verbose) message("    OCR processing page ", page_num, "...")
    
    ocr_result <- process_single_page_ocr(pdf_path, page_num, density, language, spell_check)
    
    if (ocr_result$success && ocr_result$word_count > 0) {
      ocr_results[[as.character(page_num)]] <- ocr_result
      if (verbose) {
        message("      Extracted ", ocr_result$word_count, " words")
      }
    } else {
      if (verbose) message("      OCR failed for page ", page_num)
      ocr_results[[as.character(page_num)]] <- list(
        success = FALSE,
        text = "",
        word_count = 0,
        error = ocr_result$error
      )
    }
  }
  
  return(ocr_results)
}

#' Process a single page with OCR
#' 
#' @param pdf_path Path to PDF file
#' @param page_num Page number to process
#' @param density Image density for OCR
#' @param language OCR language
#' @param spell_check Enable spell checking
#' 
#' @return List with OCR results
process_single_page_ocr <- function(pdf_path, page_num, density = 300, 
                                    language = "eng", spell_check = FALSE) {
  
  tryCatch({
    # Convert PDF page to image
    page_image <- magick::image_read_pdf(pdf_path, pages = page_num, density = density)
    page_image <- magick::image_convert(page_image, type = "Grayscale")
    
    # Apply OCR with multiple approaches
    ocr_result <- perform_ocr_with_fallbacks(page_image, language)
    
    # Apply spell check if enabled and successful
    if (spell_check && ocr_result$success && nchar(stringr::str_trim(ocr_result$text)) > 0) {
      ocr_result$text <- apply_spell_check(ocr_result$text, 
                                           protect_technical_terms = TRUE, 
                                           verbose = FALSE)
      
      # Update word count after spell checking
      corrected_words <- stringr::str_extract_all(ocr_result$text, "\\b[A-Za-z]+\\b")[[1]]
      ocr_result$word_count <- length(corrected_words)
      ocr_result$spell_checked <- TRUE
    } else {
      ocr_result$spell_checked <- FALSE
    }
    
    return(ocr_result)
    
  }, error = function(e) {
    return(list(
      success = FALSE,
      text = "",
      word_count = 0,
      error = e$message,
      best_approach = NULL,
      spell_checked = FALSE
    ))
  })
}

#' Perform OCR with multiple fallback approaches
#' 
#' @param page_image Magick image object
#' @param language OCR language
#' 
#' @return List with best OCR result
perform_ocr_with_fallbacks <- function(page_image, language = "eng") {
  
  # Define preprocessing approaches
  preprocess_approaches <- list(
    basic = function(img) {
      img %>%
        magick::image_resize("150%") %>%
        magick::image_enhance()
    },
    enhanced = function(img) {
      img %>%
        magick::image_resize("200%") %>%
        magick::image_contrast(sharpen = 2) %>%
        magick::image_enhance() %>%
        magick::image_despeckle()
    },
    noise_reduced = function(img) {
      img %>%
        magick::image_resize("180%") %>%
        magick::image_despeckle() %>%
        magick::image_enhance() %>%
        magick::image_threshold(type = "white", threshold = "80%")
    }
  )
  
  # Create tesseract engine
  engine <- tesseract::tesseract(language = language)
  
  best_result <- list(
    text = "",
    success = FALSE,
    word_count = 0,
    best_approach = NULL,
    confidence = 0
  )
  
  best_score <- 0
  
  # Try each approach
  for (approach_name in names(preprocess_approaches)) {
    tryCatch({
      # Preprocess image
      processed_img <- preprocess_approaches[[approach_name]](page_image)
      
      # Perform OCR
      ocr_text <- tesseract::ocr(processed_img, engine = engine)
      
      # Calculate quality score
      word_count <- length(stringr::str_split(stringr::str_trim(ocr_text), "\\s+")[[1]])
      
      # Confidence estimation
      confidence <- if(exists("estimate_ocr_confidence")) {
        estimate_ocr_confidence(ocr_text)
      } else {
        85
      }
      score <- word_count * (confidence / 100)
      
      if (score > best_score && word_count > 0) {
        best_result <- list(
          text = ocr_text,
          success = TRUE,
          word_count = word_count,
          best_approach = approach_name,
          confidence = confidence
        )
        best_score <- score
      }
      
    }, error = function(e) {
      # Continue to next approach
    })
  }
  
  return(best_result)
}

#' Apply spell checking to OCR text
#' 
#' @param text Text to spell check
#' @param protect_technical_terms Whether to protect technical terms
#' @param verbose Enable verbose output
#' 
#' @return Corrected text
apply_spell_check <- function(text, protect_technical_terms = TRUE, verbose = FALSE) {
  
  # Quick return if no text
  if (is.null(text) || nchar(stringr::str_trim(text)) == 0) {
    return(text)
  }
  
  # Get protected terms
  technical_terms_available <- FALSE
  protected_terms <- character(0)
  
  if (protect_technical_terms) {
    # Try to use loaded technical_terms module
    if (exists("technical_terms") && exists("enhanced_spell_check")) {
      technical_terms_available <- TRUE
      protected_terms <- technical_terms
      
      tryCatch({
        hunspell_config <- if (exists("create_hunspell_config")) {
          create_hunspell_config()
        } else {
          list(available = FALSE)
        }
        
        spell_result <- enhanced_spell_check(
          text = text,
          hunspell_config = hunspell_config,
          protected_terms = protected_terms,
          verbose = verbose
        )
        
        return(spell_result$corrected_text)
        
      }, error = function(e) {
        if (verbose) {
          message("Enhanced spell check failed, falling back to basic: ", e$message)
        }
      })
    }
    
    # Load technical_terms if available
    if (!technical_terms_available && file.exists("technical_terms.R")) {
      tryCatch({
        source("technical_terms.R", local = TRUE)
        if (exists("technical_terms")) {
          protected_terms <- technical_terms
          technical_terms_available <- TRUE
        }
      }, error = function(e) {
        if (verbose) {
          message("Failed to load technical_terms.R: ", e$message)
        }
      })
    }
    
    # Fallback: basic technical terms
    if (!technical_terms_available) {
      protected_terms <- c(
        # Common scientific terms
        "PFAS", "PFOA", "PFOS", "PFBS", "PFNA", "PFHxS", "PFDA", "FOSA", "PFOSA",
        "GenX", "ADONA", "AFFF", "fluorotelomer", "perfluoroalkyl", "polyfluoroalkyl",
        "smithsonite", "calcite", "dolomite", "aragonite", "siderite", "rhodochrosite",
        "cerussite", "anglesite", "galena", "sphalerite", "pyrite", "marcasite",
        "hematite", "goethite", "lepidocrocite", "ferrihydrite", "maghemite",
        "magnetite", "akaganeite", "schwertmannite", "jarosite", "gypsum", "barite",
        "pH", "Eh", "redox", "alkalinity", "hardness", "conductivity", "turbidity",
        "arsenate", "arsenite", "sulfate", "sulfide", "chloride", "fluoride",
        "nitrate", "nitrite", "phosphate", "carbonate", "bicarbonate", "hydroxide",
        "ICPMS", "ICPOES", "GCMS", "LCMS", "XRD", "XRF", "XPS", "SEM", "TEM",
        "FTIR", "Raman", "NMR", "DSC", "TGA", "BET", "zeta", "DLS",
        "adsorption", "desorption", "sorption", "complexation", "precipitation"
      )
    }
  }
  
  # Basic spell checking
  if (!requireNamespace("hunspell", quietly = TRUE)) {
    if (verbose) {
      message("Spell checking requires 'hunspell' package - text returned unchanged")
    }
    return(text)
  }
  
  tryCatch({
    words <- stringr::str_extract_all(text, "\\b[A-Za-z]+\\b")[[1]]
    if (length(words) == 0) return(text)
    
    # Create protected terms lookup
    protected_lookup <- if (length(protected_terms) > 0) {
      tolower(protected_terms)
    } else {
      character(0)
    }
    
    corrections_made <- 0
    protected_count <- 0
    corrected_text <- text
    
    # Get unique words to check
    unique_words <- unique(words)
    
    for (word in unique_words) {
      word_lower <- tolower(word)
      
      # Skip protected terms
      if (word_lower %in% protected_lookup) {
        protected_count <- protected_count + sum(words == word)
        next
      }
      
      # Skip short words and all-caps
      if (nchar(word) <= 2 || word == toupper(word)) {
        next
      }
      
      # Check if word is misspelled
      if (!hunspell::hunspell_check(word)) {
        suggestions <- hunspell::hunspell_suggest(word)[[1]]
        if (length(suggestions) > 0) {
          # Use first suggestion if similar enough
          if (requireNamespace("stringdist", quietly = TRUE)) {
            similarity <- stringdist::stringdist(word, suggestions[1], method = "jw")
            if (similarity < 0.3) {
              pattern <- paste0("\\b", escapeRegex(word), "\\b")
              corrected_text <- stringr::str_replace_all(corrected_text, pattern, suggestions[1])
              corrections_made <- corrections_made + 1
            }
          } else {
            pattern <- paste0("\\b", escapeRegex(word), "\\b")
            corrected_text <- stringr::str_replace_all(corrected_text, pattern, suggestions[1])
            corrections_made <- corrections_made + 1
          }
        }
      }
    }
    
    return(corrected_text)
    
  }, error = function(e) {
    if (verbose) {
      message("Spell check failed: ", e$message)
    }
    return(text)
  })
}

#' Extract enhanced metadata from PDF
#' 
#' @param pdf_info_data PDF info from pdftools
#' @param file_path Path to PDF file
#' @param word_count Final word count
#' @param page_count Number of pages
#' 
#' @return Enhanced metadata list
extract_enhanced_metadata <- function(pdf_info_data, file_path, word_count, page_count) {
  
  # Basic metadata from PDF
  basic_metadata <- list(
    title = pdf_info_data$title %||% basename(file_path),
    author = pdf_info_data$author %||% NA,
    subject = pdf_info_data$subject %||% NA,
    creator = pdf_info_data$creator %||% NA,
    producer = pdf_info_data$producer %||% NA,
    created = pdf_info_data$created %||% NA,
    modified = pdf_info_data$modified %||% NA,
    pages = page_count
  )
  
  # Enhanced metadata
  file_info <- file.info(file_path)
  enhanced_metadata <- list(
    filename = basename(file_path),
    filepath = file_path,
    file_size_mb = round(file_info$size / (1024^2), 2),
    file_modified = file_info$mtime,
    total_words = word_count,
    avg_words_per_page = round(word_count / page_count, 2),
    extraction_timestamp = Sys.time(),
    r_version = R.version.string,
    pdftools_version = as.character(packageVersion("pdftools"))
  )
  
  return(c(basic_metadata, enhanced_metadata))
}

#' Simple PDF reading function
#' 
#' @param file_path Path to PDF file
#' @param use_ocr Enable OCR fallback
#' @param verbose Enable logging
#' @param tier_context Processing tier context
#' 
#' @return List with success status and text
simple_pdf_read <- function(file_path, use_ocr = TRUE, verbose = FALSE, tier_context = "lightning") {  
  result <- enhanced_pdf_read(
    file_path = file_path,
    use_ocr_fallback = use_ocr,
    verbose = verbose,
    tier_context = tier_context
  )
  
  return(list(
    success = result$success,
    text = result$text,
    error = result$error
  ))
}

#' Batch PDF reading function
#' 
#' @param pdf_directory Directory containing PDF files
#' @param pattern File pattern
#' @param use_parallel Enable parallel processing
#' @param max_cores Maximum cores to use
#' @param ... Additional arguments passed to enhanced_pdf_read
#' 
#' @return Named list of PDF reading results
batch_pdf_read <- function(pdf_directory, pattern = "\\.pdf$", 
                           use_parallel = TRUE, max_cores = NULL, ...) {
  
  # Find PDF files
  pdf_files <- list.files(path = pdf_directory, pattern = pattern, 
                          full.names = TRUE, ignore.case = TRUE)
  
  if (length(pdf_files) == 0) {
    stop("No PDF files found in directory: ", pdf_directory)
  }
  
  message("Found ", length(pdf_files), " PDF files")
  
  # Determine processing approach
  if (use_parallel && requireNamespace("parallel", quietly = TRUE) && length(pdf_files) > 1) {
    
    # Setup parallel processing
    num_cores <- if (is.null(max_cores)) {
      min(parallel::detectCores() - 1, length(pdf_files))
    } else {
      min(max_cores, length(pdf_files))
    }
    
    if (num_cores > 1) {
      message("Using parallel processing with ", num_cores, " cores")
      
      cl <- parallel::makeCluster(num_cores)
      on.exit(parallel::stopCluster(cl), add = TRUE)
      
      # Load required packages on workers
      parallel::clusterEvalQ(cl, {
        library(pdftools)
        library(stringr)
        library(magick)
        library(tesseract)
      })
      
      # Export functions to workers
      parallel::clusterExport(cl, c(
        "enhanced_pdf_read", "apply_ocr_to_pages", "process_single_page_ocr",
        "perform_ocr_with_fallbacks", "apply_spell_check", "extract_enhanced_metadata"
      ), envir = environment())
      
      # Process PDFs in parallel
      pdf_results <- parallel::parLapply(cl, pdf_files, function(f) {
        enhanced_pdf_read(f, ...)
      })
      
    } else {
      pdf_results <- lapply(pdf_files, function(f) enhanced_pdf_read(f, ...))
    }
  } else {
    pdf_results <- lapply(pdf_files, function(f) enhanced_pdf_read(f, ...))
  }
  
  # Name results by filename
  names(pdf_results) <- basename(pdf_files)
  
  # Summary statistics
  successful_reads <- pdf_results[sapply(pdf_results, function(x) x$success)]
  failed_reads <- pdf_results[sapply(pdf_results, function(x) !x$success)]
  
  message("\nBATCH PROCESSING SUMMARY:")
  message("  Successful: ", length(successful_reads), "/", length(pdf_results))
  message("  Failed: ", length(failed_reads), "/", length(pdf_results))
  
  if (length(failed_reads) > 0) {
    message("\nFAILED FILES:")
    for (name in names(failed_reads)) {
      message("  - ", name, ": ", failed_reads[[name]]$error)
    }
  }
  
  return(pdf_results)
}

#' Enhanced needs_ocr_processing with smart detection
#' 
#' @param pdf_file Path to PDF file
#' @param text_extracted Already extracted text
#' @param confidence_threshold Text density threshold
#' @param page_sample_size Number of pages to sample
#' 
#' @return List with OCR recommendation and analysis
needs_ocr_processing_smart <- function(pdf_file, text_extracted = NULL, 
                                       confidence_threshold = 0.3, 
                                       page_sample_size = 3) {
  
  tryCatch({
    # Extract text if not provided
    if (is.null(text_extracted)) {
      text_extracted <- pdftools::pdf_text(pdf_file)
    }
    
    total_pages <- length(text_extracted)
    
    # Quick analysis for small documents
    if (total_pages <= 3) {
      page_word_counts <- sapply(text_extracted, function(p) {
        cleaned_page <- stringr::str_trim(p)
        if (nchar(cleaned_page) == 0) return(0)
        length(stringr::str_split(cleaned_page, "\\s+")[[1]])
      })
      
      avg_words_per_page <- mean(page_word_counts)
      needs_ocr <- avg_words_per_page < 50
      
      return(list(
        needs_ocr = needs_ocr,
        strategy = if (needs_ocr) "full_document_ocr" else "no_ocr_needed",
        target_pages = if (needs_ocr) 1:total_pages else integer(0),
        confidence = if (needs_ocr) 0.8 else 0.2,
        analysis = list(
          total_pages = total_pages,
          avg_words_per_page = avg_words_per_page
        ),
        recommendation = paste0(
          if (needs_ocr) "OCR recommended for all " else "No OCR needed - ", 
          total_pages, " pages"
        )
      ))
    }
    
    # For larger documents, use sampling approach
    sample_pages <- unique(c(
      1,                                    # First page
      ceiling(total_pages / 2),            # Middle page
      total_pages,                         # Last page
      sample(2:(total_pages-1), min(2, max(0, total_pages-3)))  # Up to 2 random pages
    ))
    
    # Analyze sample pages
    page_analyses <- sapply(sample_pages, function(page_idx) {
      page_text <- text_extracted[page_idx]
      cleaned_text <- stringr::str_trim(page_text)
      word_count <- if (nchar(cleaned_text) == 0) 0 else length(stringr::str_split(cleaned_text, "\\s+")[[1]])
      
      return(list(
        page = page_idx,
        word_count = word_count,
        needs_ocr = word_count < 50
      ))
    })
    
    # Overall recommendation
    ocr_recommended_pages <- sum(sapply(page_analyses, function(x) x$needs_ocr))
    document_needs_ocr <- (ocr_recommended_pages / length(sample_pages)) > 0.5
    
    if (document_needs_ocr) {
      # Find all pages that likely need OCR
      all_page_word_counts <- sapply(text_extracted, function(p) {
        cleaned_page <- stringr::str_trim(p)
        if (nchar(cleaned_page) == 0) return(0)
        length(stringr::str_split(cleaned_page, "\\s+")[[1]])
      })
      
      target_pages <- which(all_page_word_counts < 50)
      
      strategy <- if (length(target_pages) == total_pages) {
        "full_document_ocr"
      } else {
        "selective_page_ocr"
      }
    } else {
      strategy <- "no_ocr_needed"
      target_pages <- integer(0)
    }
    
    return(list(
      needs_ocr = document_needs_ocr,
      strategy = strategy,
      target_pages = target_pages,
      confidence = ocr_recommended_pages / length(sample_pages),
      analysis = list(
        total_pages = total_pages,
        pages_sampled = length(sample_pages),
        ocr_recommended_pages = ocr_recommended_pages
      ),
      recommendation = paste0(
        "Strategy: ", strategy, 
        " (", length(target_pages), " pages)"
      )
    ))
    
  }, error = function(e) {
    return(list(
      needs_ocr = TRUE,  # Conservative fallback
      strategy = "error_fallback",
      target_pages = if (!is.null(text_extracted)) 1:length(text_extracted) else 1,
      confidence = 1.0,
      error = e$message,
      recommendation = "Error in analysis - recommend full OCR"
    ))
  })
}

# ---- HELPER FUNCTIONS ----

#' NULL coalescing operator
`%||%` <- function(x, y) if (is.null(x)) y else x

#' Escape regex special characters
escapeRegex <- function(string) {
  gsub("([.|()\\^{}+$*?]|\\[|\\])", "\\\\\\1", string)
}

# ---- MODULE INITIALIZATION ----

#' Check for required packages and provide informative messages
.check_pdf_reader_dependencies <- function() {
  required_packages <- c("pdftools", "magick", "tesseract", "stringr")
  optional_packages <- c("hunspell", "stringdist", "parallel")
  
  missing_required <- required_packages[!sapply(required_packages, requireNamespace, quietly = TRUE)]
  missing_optional <- optional_packages[!sapply(optional_packages, requireNamespace, quietly = TRUE)]
  
  if (length(missing_required) > 0) {
    stop("Required packages missing for pdf_reader.R: ", 
         paste(missing_required, collapse = ", "))
  }
  
  if (length(missing_optional) > 0) {
    message("Optional packages missing (some features disabled): ", 
            paste(missing_optional, collapse = ", "))
  }
  
  # Check for technical_terms integration
  if (file.exists("technical_terms.R")) {
    tryCatch({
      source("technical_terms.R", local = TRUE)
      if (exists("technical_terms")) {
        message("Technical terms integration available (", length(technical_terms), " terms)")
      }
    }, error = function(e) {
      message("Technical terms module found but failed to load: ", e$message)
    })
  }
  
  # Check for three-tier OCR integration
  if (exists("get_three_tier_ocr_config")) {
    message("Three-tier OCR integration: AVAILABLE")
  }
  
  # Test OCR system
  tryCatch({
    test_image <- magick::image_blank(50, 20, "white") %>%
      magick::image_annotate("TEST", size = 12, color = "black")
    test_ocr <- tesseract::ocr(test_image)
    message("PDF Reader module loaded successfully with OCR support")
  }, error = function(e) {
    warning("OCR system test failed - OCR features may not work: ", e$message)
  })
}

# Run dependency check when module is loaded
.check_pdf_reader_dependencies()

# ---- EXPORTED FUNCTIONS ----
# Main functions available when this module is sourced:
# - enhanced_pdf_read(): Full-featured PDF reading with OCR (THREE-TIER OPTIMIZED)
# - simple_pdf_read(): Basic PDF reading wrapper (Lightning tier by default)
# - batch_pdf_read(): Process multiple PDFs
# - apply_ocr_to_pages(): OCR specific pages (tier-aware)
# - process_single_page_ocr(): OCR single page
# - needs_ocr_processing_smart(): Smart OCR detection (three-tier compatible)

# ================================================================================
# End of pdf_reader.R module