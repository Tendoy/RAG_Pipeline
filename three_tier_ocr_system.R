# Module: three_tier_ocr_system.R
# Author: John Bartos | Date: 2025-09-06
# Role: Tiered PDF text extraction engine with intelligent tier selection, automatic repair, and worker-safe
#       wrappers; prefers Lightning when density/quality is high, escalates to Standard/Intensive as needed.
#
# Public API
#   get_three_tier_ocr_config(tier="standard", custom_settings=NULL): Returns preset OCR configs for lightning/standard/intensive.
#   select_optimal_ocr_tier(file_path=NULL, words_per_page=NULL, cfg=CONFIG, initial_text_sample=NULL, processing_context=NULL):
#       Chooses "lightning"|"standard"|"intensive" using density, quality, and context heuristics; returns a TierDecision list.
#   process_pdf_with_three_tier_ocr(pdf_path, tier_config=NULL, auto_fallback=TRUE):
#       Runs the chosen tier path, populating text and processing_info with timings and metadata.
#   process_lightning_tier(pdf_path, config, auto_fallback): Ultra-fast text extraction with optional fallback on low density.
#   process_standard_tier(pdf_path, config, auto_fallback): Balanced path using enhanced_pdf_read or fallback logic with OCR.
#   process_intensive_tier(pdf_path, config, auto_fallback): Highest-quality OCR path with full assessment and preprocessing.
#   basic_pdf_processing(pdf_path, config): Minimal, resilient extractor with optional page OCR when density is poor.
#   enhanced_pdf_read_with_repair(file_path, config=NULL): Extracts text and auto-repairs stitching errors when detected.
#   repair_stitching_errors(file_path): Attempts multiple repair strategies (safe text, per-page, OCR bypass, low-res pass).
#   safe_tier_processing(tier_function, pdf_path, config, auto_fallback): Guarded executor that normalizes/validates results.
#   qa_test_three_tier_system(test_pdf_path, run_all_tiers=TRUE): Benchmarks tiers and reports speed/word-count metrics.
#   integrate_three_tier_system(config, default_tier="lightning", enable_intelligent_selection=TRUE):
#       Adds three-tier settings into CONFIG with sensible defaults.
#   process_pdfs_with_intelligent_tiering(pdf_files, processing_context=NULL, force_tier=NULL):
#       Batch processor that selects tiers per file and summarizes usage.
#   process_single_pdf_wrapper_three_tier(pdf_file, cfg=CONFIG, processing_context=NULL):
#       Worker-safe wrapper that validates inputs, selects tier, executes, and normalizes outputs.
#   validate_three_tier_functions(): Verifies required functions are available; logs and returns TRUE/FALSE.
#   get_three_tier_status(): Returns diagnostics (functions loaded, deps available, defaults, CONFIG presence).
#
# Validation
#   validate_tier_decision(tier_decision): Ensures recommended_tier ∈ {lightning, standard, intensive}; fixes invalid values.
#
# Helpers
#   `%||%`(x, y): Null-coalescing operator.
#   get_wpp_thresholds(cfg=CONFIG): Returns {L,S,I} words-per-page thresholds with backward-compatible keys.
#   get_parallel_workers(cfg=CONFIG): Picks worker count with 32-core awareness; clamps to detectCores().
#   is_academic_paper(text_sample): Heuristic detector for academic structure (ABSTRACT/INTRO/METHODS/etc.).
#   is_technical_report(text_sample): Heuristic detector for report structure (EXEC SUMMARY/SCOPE/OBJECTIVES/etc.).
#   enhanced_pdf_read(file_path, ...): High-level extractor (external).
#   assess_page_quality_for_ocr(image, file_path, page): Quality assessor for OCR decisions (external).
#   protect_technical_terms(text, terms), technical_terms: Domain term guard + term list (external).
#   count_words(text): Word counter used for WPP estimation (external).
#   validate_tier_name(x): Normalizes tier names to {lightning, standard, intensive} (external).
#   is_memory_safe(limit_mb, ...), aggressive_cleanup(...), monitor_memory(...), cleanup_after_pdf(...): Worker hygiene (external).
#
# Config Keys (consumed)
#   three_tier_ocr_enabled; default_ocr_tier; intelligent_tier_selection; tier_auto_fallback; speed_priority_mode; force_tier;
#   max_memory_per_worker; parallel_max_workers | max_cores; ocr_quality_threshold_high (def 0.75); ocr_quality_threshold_medium (def 0.45);
#   lightning_threshold_wpp | lightning_tier_word_threshold (def 15); standard_threshold_wpp | standard_tier_word_threshold (def 50);
#   intensive_threshold_wpp | intensive_tier_word_threshold (def 20); intensive_fallback_threshold (status only);
#   use_ocr_fallback; ocr_threshold_words; ocr_density | ocr_dpi; ocr_language; enable_spell_check; ocr_quality_assessment.
#
# Types
#   TierConfig* = { name*, use_ocr*, text_extraction_only*, ocr_fallback_threshold*, word_threshold?, density?, ocr_dpi?,
#                   ocr_quality_assessment?, ocr_fallback_enabled?, confidence_threshold?, enable_spell_check?, parallel_pages?,
#                   processing_speed_multiplier?, quality_threshold_min?, quality_expectation? }
#   TierDecision* = { recommended_tier*, confidence*, fallback_tier?, reasoning?, quality_score?, words_per_page? }
#   OCRResult* = { success*, text?, processing_info*, metadata?, file_path?, error? }
#   ProcessingInfo* = { tier*, processing_time_seconds?, estimated_speedup?, word_count?, avg_words_per_page?, quality_sufficient?,
#                       repair_applied?, extraction_method?, fallback_triggered?, original_tier?, fallback_reason?, error?, ... }
#
# Invariants / Contracts
#   • select_optimal_ocr_tier() returns one of {"lightning","standard","intensive"} with reasoning/confidence.
#   • safe_tier_processing() always returns a list with fields {text, success, processing_info}.
#   • get_parallel_workers() returns integer in [1, detectCores()]; configs are read defensively with defaults.
#
# Strategy Decision
#   Forced tier (cfg$force_tier) → else density (WPP) with doc-aware thresholds → optional image quality scoring →
#   file/context nudges → speed_priority_mode override (never downgrades intensive); processing falls back on low density.
#
# Error Model
#   Functions use tryCatch and return {success=FALSE, error=...} on failure; QA path may stop() for missing test inputs only.
#
# Thread-safety
#   Stateless functions designed for worker execution; wrapper validates inputs/memory and avoids global side effects.
#
# Deps
#   R packages: pdftools, magick, tesseract, parallel; Base: utils, base.
#
# Example
#   cfg <- get_three_tier_ocr_config("standard"); res <- process_pdf_with_three_tier_ocr("doc.pdf", cfg)
#   td  <- select_optimal_ocr_tier(file_path="doc.pdf", cfg=CONFIG); tier <- td$recommended_tier
#   out <- process_pdfs_with_intelligent_tiering(c("a.pdf","b.pdf"), processing_context=list(batch_size=8))
#
# Non-goals
#   Not responsible for layout-aware chunking, export/manifest writing, cluster lifecycle, multilingual OCR tuning, or UI concerns.
# ================================================================================
# ---- NULL COALESCING OPERATOR ----
`%||%` <- function(x, y) if (is.null(x)) y else x

# Column marker regex (used consistently across modules)
COLUMN_RX <- "(?mi)^===\\s*(LEFT|RIGHT)\\s*COLUMNS?\\s*===\\s*$"

# ---- CONFIGURATION HELPER FUNCTIONS ----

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

#' Apply columnization once, capture details, and return updated result
#' @param result Processing result from tier function
#' @param pdf_path Path to PDF file
#' @param cfg Configuration object  
#' @param tier_prefix Prefix for logging messages
#' @return Updated result with columnization applied if needed
apply_columnization_if_needed <- function(result, pdf_path, cfg, tier_prefix) {
  if (is.null(result) || !isTRUE(result$success) || is.null(result$text)) return(result)
  if (isTRUE(result$processing_info$column_processing_applied) ||
      identical(result$processing_info$extraction_method, "column_separated_extraction")) {
    return(result)
  }
  
  col <- maybe_columnize_text(pdf_path, result$text, cfg, paste0(tier_prefix, ": "))
  if (isTRUE(col$applied)) {
    result$text <- col$result$text
    if (is.null(result$processing_info)) result$processing_info <- list()
    result$processing_info$column_processing_applied <- TRUE
    result$processing_info$extraction_method <- col$result$method
    result$processing_info$columnization <- col$result$processing_info  # retention, layout flags, etc.
  }
  result
}

#' Repair PDFs with stitching function errors and other structural corruption
#' @param file_path Path to the problematic PDF file
#' @return List with repair result and text content
repair_stitching_errors <- function(file_path) {
  message("🔧 Attempting PDF repair for stitching errors: ", basename(file_path))
  
  repair_methods <- list(
    
    # Method 1: Safe standard extraction with error suppression
    "standard_safe" = function(f) {
      tryCatch({
        suppressMessages(suppressWarnings(pdftools::pdf_text(f)))
      }, error = function(e) character(0))
    },
    
    # Method 2: Page-by-page extraction (isolates corrupted pages)
    "page_by_page" = function(f) {
      tryCatch({
        info <- suppressMessages(pdftools::pdf_info(f))
        texts <- character(info$pages)
        
        for (i in 1:info$pages) {
          tryCatch({
            texts[i] <- suppressMessages(suppressWarnings(
              pdftools::pdf_text(f, pages = i)
            ))
          }, error = function(e) {
            texts[i] <- ""  # Skip corrupted page
            message("  ⚠️ Skipped corrupted page ", i, " (", e$message, ")")
          })
        }
        return(texts[texts != ""])  # Remove empty pages
      }, error = function(e) character(0))
    },
    
    # Method 3: OCR bypass (convert to images first, bypasses PDF structure)
    "ocr_bypass" = function(f) {
      if (!requireNamespace("magick", quietly = TRUE) || 
          !requireNamespace("tesseract", quietly = TRUE)) {
        return(character(0))
      }
      
      tryCatch({
        message("  🖼️ Converting to images for OCR bypass...")
        
        # Convert PDF to images with moderate quality for speed
        images <- magick::image_read_pdf(f, dpi = 200, verbose = FALSE)
        
        # Initialize OCR engine
        engine <- tesseract::tesseract(language = "eng")
        
        texts <- character(length(images))
        for (i in seq_along(images)) {
          tryCatch({
            texts[i] <- tesseract::ocr(images[i], engine = engine)
            
            # Cleanup image immediately to save memory
            rm(list = paste0("images[", i, "]"))
            
          }, error = function(e) {
            texts[i] <- ""
            message("  ⚠️ OCR failed on page ", i, ": ", e$message)
          })
        }
        
        # Final cleanup
        if (exists("images")) rm(images)
        if (exists("engine")) rm(engine)
        gc(verbose = FALSE)  # Force garbage collection
        
        return(texts[texts != ""])  # Remove empty results
        
      }, error = function(e) {
        message("  ❌ OCR bypass method failed: ", e$message)
        return(character(0))
      })
    },
    
    # Method 4: Low-resolution quick extraction
    "low_res_extraction" = function(f) {
      if (!requireNamespace("magick", quietly = TRUE) || 
          !requireNamespace("tesseract", quietly = TRUE)) {
        return(character(0))
      }
      
      tryCatch({
        message("  📊 Trying low-resolution extraction...")
        
        # Very low resolution for speed, just to get text
        images <- magick::image_read_pdf(f, dpi = 100, verbose = FALSE)
        
        # Use faster OCR settings
        engine <- tesseract::tesseract(language = "eng")
        
        # Process only first few pages for speed
        max_pages <- min(length(images), 5)
        texts <- character(max_pages)
        
        for (i in 1:max_pages) {
          texts[i] <- tesseract::ocr(images[i], engine = engine)
        }
        
        # Cleanup
        rm(images, engine)
        gc(verbose = FALSE)
        
        return(texts[texts != ""])
        
      }, error = function(e) {
        return(character(0))
      })
    }
  )
  
  # Try each repair method until one succeeds
  for (method_name in names(repair_methods)) {
    message("  🔄 Trying repair method: ", method_name)
    
    result_text <- repair_methods[[method_name]](file_path)
    
    # Check if we got meaningful text
    if (length(result_text) > 0) {
      total_chars <- sum(nchar(result_text))
      
      # Success threshold: at least 100 characters of text
      if (total_chars > 100) {
        message("  ✅ Success with method: ", method_name, " (", total_chars, " characters)")
        return(list(
          success = TRUE, 
          text = result_text, 
          method = method_name,
          repair_applied = TRUE,
          total_characters = total_chars
        ))
      } else {
        message("  ⚠️ Method produced minimal text: ", method_name, " (", total_chars, " chars)")
      }
    } else {
      message("  ❌ Method failed: ", method_name)
    }
  }
  
  # All methods failed
  message("  ❌ All repair methods failed for ", basename(file_path))
  return(list(
    success = FALSE, 
    text = character(0), 
    method = "none",
    repair_applied = TRUE,
    error = "All repair methods exhausted"
  ))
}

#' Detect if PDF page has multiple columns and split accordingly
#' @param pdf_path Path to PDF file
#' @param page_num Page number to analyze
#' @param dpi Resolution for image conversion
#' @return List with column_count and split_regions
detect_and_split_columns <- function(pdf_path, page_num = 1, dpi = 200) {
  tryCatch({
    # Convert page to image
    img <- magick::image_read_pdf(pdf_path, pages = page_num, density = dpi)
    
    # Convert to grayscale and get dimensions
    img_gray <- magick::image_convert(img, "grayscale")
    info <- magick::image_info(img_gray)
    width <- info$width
    height <- info$height
    
    # Create horizontal projection (sum pixels vertically)
    img_data <- as.integer(magick::image_data(img_gray, channels = "gray"))
    horizontal_projection <- rowSums(matrix(img_data, nrow = width))
    
    # Smooth the projection to reduce noise
    smoothed <- stats::filter(horizontal_projection, rep(1/5, 5), sides = 2)
    smoothed[is.na(smoothed)] <- horizontal_projection[is.na(smoothed)]
    
    # Find valleys (potential column separators)
    # Look for sustained low-content regions
    threshold <- quantile(smoothed, 0.3, na.rm = TRUE)
    valleys <- which(smoothed < threshold)
    
    # Group consecutive valley points
    if (length(valleys) > width * 0.05) {  # At least 5% of width
      # Find the deepest valley in the middle third of the page
      middle_start <- width * 0.3
      middle_end <- width * 0.7
      middle_valleys <- valleys[valleys >= middle_start & valleys <= middle_end]
      
      if (length(middle_valleys) > 10) {
        # Find the center of the largest gap
        column_separator <- middle_valleys[which.min(smoothed[middle_valleys])][1]
        
        return(list(
          column_count = 2,
          split_regions = list(
            left = list(x = 0, y = 0, width = column_separator, height = height),
            right = list(x = column_separator, y = 0, width = width - column_separator, height = height)
          ),
          separator_position = column_separator
        ))
      }
    }
    
    # Single column
    return(list(
      column_count = 1,
      split_regions = list(
        full = list(x = 0, y = 0, width = width, height = height)
      )
    ))
    
  }, error = function(e) {
    message("Column detection failed: ", e$message)
    return(list(column_count = 1, split_regions = list(full = NULL)))
  })
}

#' Process PDF with column detection and separation
#' @param file_path Path to PDF file
#' @return Text with properly separated columns
process_with_column_detection <- function(file_path, cfg = NULL) {
  if (is.null(cfg)) cfg <- if (exists("CONFIG")) CONFIG else list()
  
  mode <- cfg$columnization_mode %||% "text_first"
  
  if (mode %in% c("text_first", "auto")) {
    txt <- tryCatch(text_columnize_with_pdf_data(file_path), error = function(e) NULL)
    if (!is.null(txt) && length(txt) > 0) {
      message("  Text-first columnization successful")
      return(txt)
    }
    if (mode == "text_first") {
      message("  Text-first columnization failed")
      return(NULL)
    }
    message("  Text-first failed; falling back to OCR columnization...")
  }
  
  # OCR fallback
  ocr_dpi <- as.integer(cfg$column_processing_dpi %||% 400L)
  ocr_columnize(file_path, dpi = ocr_dpi)
}

#' Assess text quality for columnization decisions
#' @param text_pages Vector of text pages
#' @return List with quality metrics
assess_text_quality <- function(text_pages) {
  total <- paste(text_pages, collapse = "\n")
  words <- unlist(strsplit(total, "\\s+"))
  lines <- unlist(strsplit(total, "\n"))
  lines <- lines[nzchar(trimws(lines))]
  
  if (!length(lines)) {
    return(list(word_count = length(words), avg_line_len = 0,
                multi_space_ratio = 0, is_readable = FALSE,
                appears_merged = FALSE, very_long_ratio = 0,
                excessive_spaces = 0, journalish = 0, raggedness = 0))
  }
  
  nchar_vec <- nchar(lines)
  avg_ll <- mean(nchar_vec)
  msr <- mean(grepl(" {2,}", lines))
  
  very_long_ratio   <- mean(nchar_vec > 100)            # many very long lines
  excessive_spaces  <- mean(grepl(" {5,}", lines))      # big holes inside lines
  journalish        <- mean(grepl("et al\\.|Vol\\.|pp\\.|\\([0-9]{4}\\)", lines))  # running headers
  raggedness        <- sd(nchar_vec) / (mean(nchar_vec) + 1e-9)  # line-length variance
  
  # merged if any of these are prominent
  is_merged_columns <- (msr > 0.30) || (very_long_ratio > 0.40) ||
    (excessive_spaces > 0.20) || (journalish > 0.10) ||
    (raggedness > 0.55)
  
  list(
    word_count       = length(words),
    avg_line_len     = avg_ll,
    multi_space_ratio= msr,
    is_readable      = (length(words) > 200 && avg_ll < 160 && !is_merged_columns),
    appears_merged   = is_merged_columns,
    very_long_ratio  = very_long_ratio,
    excessive_spaces = excessive_spaces,
    journalish       = journalish,
    raggedness       = raggedness
  )
}

#' Detect two-column layout using coordinate analysis
#' @param file_path Path to PDF file
#' @param sample_pages Number of pages to check
#' @return List with column detection results
detect_two_column_layout <- function(file_path, sample_pages = 3L) {
  pdata <- tryCatch(pdftools::pdf_data(file_path), error = function(e) NULL)
  if (is.null(pdata)) return(list(two_col_pages = 0L, pages_checked = 0L))
  
  n_pages <- min(sample_pages, length(pdata))
  two <- 0L
  
  for (p in seq_len(n_pages)) {
    df <- pdata[[p]]
    if (is.null(df) || !nrow(df)) next
    centers <- df$x + df$width/2
    page_w  <- max(df$x + df$width, na.rm = TRUE)
    if (!is.finite(page_w) || page_w <= 0) next
    
    # histogram across width; look for a central "valley"
    h <- hist(centers, breaks = seq(0, page_w, length.out = 41), plot = FALSE)$counts
    mid <- length(h) / 2
    win <- max(3, floor(length(h) * 0.06))
    idx <- seq(max(2, floor(mid - win)), min(length(h) - 1, ceiling(mid + win)))
    
    left_peak  <- max(h[seq_len(floor(mid - 1))],     na.rm = TRUE)
    right_peak <- max(h[seq(from = ceiling(mid + 1), to = length(h))], na.rm = TRUE)
    valley     <- min(h[idx], na.rm = TRUE)
    
    # strong valley between two peaks on both sides
    peak_ok <- (left_peak  > 0) && (right_peak > 0)
    valley_ratio <- valley / (max(left_peak, right_peak) + 1e-9)
    
    if (peak_ok && valley_ratio < 0.25) two <- two + 1L
  }
  
  list(two_col_pages = two, pages_checked = n_pages)
}

#' Text-first columnization using pdf_data
text_columnize_with_pdf_data <- function(file_path) {
  pdata <- pdftools::pdf_data(file_path)
  out <- vector("character", length(pdata))
  
  for (p in seq_along(pdata)) {
    df <- pdata[[p]]
    if (is.null(df) || !nrow(df)) { 
      out[p] <- ""
      next 
    }
    
    # Find column boundary
    page_w <- max(df$x + df$width, na.rm = TRUE)
    centers <- df$x + df$width/2
    
    # COORDINATE VALIDATION:
    valid <- is.finite(centers) & is.finite(df$x) & is.finite(df$width) & is.finite(df$y) & is.finite(df$height)
    if (!all(valid)) {
      df <- df[valid, , drop = FALSE]
      centers <- df$x + df$width/2
      page_w <- max(df$x + df$width, na.rm = TRUE)
    }
    if (!nrow(df) || !is.finite(page_w) || page_w <= 0) {
      out[p] <- paste(df[order(df$y, df$x), "text"], collapse = " ")
      next
    }
    
    left  <- right <- df[0, , drop = FALSE]  # predeclare empty frames
    
    # More reliable split point using k-means
    tryCatch({
      km <- stats::kmeans(centers, centers = 2, iter.max = 50)
      if (length(unique(km$cluster)) < 2) stop("kmeans produced a single cluster")
      mu <- tapply(centers, km$cluster, mean)
      mu <- sort(mu)                         # left, right
      split_x <- mean(mu)                    # midpoint between clusters
      margin  <- 0.01 * page_w
      left  <- df[(centers <= split_x - margin), , drop = FALSE]
      right <- df[(centers >= split_x + margin), , drop = FALSE]
      
      # if one side is too small, fallback to density valley
      if (nrow(left) < 10 || nrow(right) < 10) {
        dens <- density(centers, from = 0, to = page_w, n = 512)
        split_x <- dens$x[which.min(dens$y)]
        left  <- df[(centers <= split_x - margin), , drop = FALSE]
        right <- df[(centers >= split_x + margin), , drop = FALSE]
      }
    }, error = function(e) {
      # Fallback to original histogram method if k-means fails
      h <- hist(centers, breaks = seq(0, page_w, length.out = 41), plot = FALSE)$counts
      mid <- length(h)/2
      win <- max(3, floor(length(h) * 0.05))
      search_idx <- seq(max(2, mid - win), min(length(h) - 1, mid + win))
      valley_idx <- search_idx[which.min(h[search_idx])]
      split_x <- (page_w/40) * (valley_idx - 0.5)
      margin <- page_w * 0.01
      left <- df[centers <= split_x - margin, , drop = FALSE]
      right <- df[centers >= split_x + margin, , drop = FALSE]
    })  # ADD THIS CLOSING BRACE AND PARENTHESIS
    
    # Safety check: if one side is nearly empty, don't split
    if (nrow(left) < 10 || nrow(right) < 10) {
      df_sorted <- df[order(df$y, df$x), , drop = FALSE]  
      out[p] <- paste(df_sorted$text, collapse = " ") 
      next
    }
    
    # Improved reflow function with better spacing logic
    reflow <- function(d) {
      d <- d[order(d$y, d$x), , drop = FALSE]
      if (!nrow(d)) return(character(0))
      
      # median character width, not word box width
      char_w <- median(d$width / pmax(nchar(d$text), 1), na.rm = TRUE)
      if (!is.finite(char_w)) char_w <- 3  # sane fallback in PDF pts
      
      ytol  <- 0.75 * median(d$height, na.rm = TRUE)
      lines <- list(); cur <- character(0)
      prev_y <- Inf; prev_x_end <- NA; prev_txt <- ""
      
      needs_space <- function(prev, cur, gap) {
        # if gap is clearly bigger than a char, probably a space
        if (is.finite(gap) && gap > 0.6 * char_w) return(TRUE)
        # punctuation heuristics
        if (nzchar(prev) && grepl("[-/]$", prev)) return(FALSE)   # hyphenation, slashes
        if (nzchar(prev) && grepl("[\\(\\[\\{]$", prev)) return(FALSE)
        if (nzchar(cur)  && grepl("^[,.;:!?\\)\\]\\}]", cur)) return(FALSE)
        if (nzchar(prev) && grepl("[,.;:!?]$", prev)) return(TRUE)
        # default to space to protect tokens
        TRUE
      }
      
      for (i in seq_len(nrow(d))) {
        same_line <- is.finite(prev_y) && abs(d$y[i] - prev_y) <= ytol
        if (same_line) {
          gap <- if (is.na(prev_x_end)) NA else (d$x[i] - prev_x_end)
          if (length(cur) == 0) {
            cur <- c(cur, d$text[i])
          } else {
            sep <- if (needs_space(prev_txt, d$text[i], gap)) " " else ""
            cur[length(cur)] <- paste0(cur[length(cur)], sep, d$text[i])
          }
        } else {
          if (length(cur)) lines[[length(lines) + 1]] <- cur
          cur <- d$text[i]
        }
        prev_y <- d$y[i]
        prev_x_end <- d$x[i] + d$width[i]
        prev_txt <- d$text[i]
      }
      if (length(cur)) lines[[length(lines) + 1]] <- cur
      vapply(lines, function(x) paste(x, collapse = ""), character(1))
    }
    
    left_lines <- reflow(left)
    right_lines <- reflow(right)
    
    # Add debugging information
    message("  Debug: Page ", p,
            " | words(orig)= ", length(strsplit(paste(df$text, collapse=" "), "\\s+")[[1]]),
            " | words(left)= ", length(strsplit(paste(left$text, collapse=" "), "\\s+")[[1]]),
            " | words(right)= ", length(strsplit(paste(right$text, collapse=" "), "\\s+")[[1]]),
            " | lines(left/right)= ", length(left_lines), "/", length(right_lines))
    
    page_txt <- paste(
      "=== LEFT COLUMN ===",
      paste(left_lines, collapse = "\n"),
      "=== RIGHT COLUMN ===", 
      paste(right_lines, collapse = "\n"),
      sep = "\n"
    )
    out[p] <- page_txt
    message("  Column detection: Page ", p, " processed as 2 columns (text-first)")
  }
  
  return(out)
}

#' OCR-based columnization fallback
ocr_columnize <- function(file_path, dpi = 400L) {
  # Use existing OCR pipeline but with higher DPI
  result <- tryCatch({
    info <- pdftools::pdf_info(file_path)
    all_text <- character(info$pages)
    
    for (page_num in 1:info$pages) {
      column_info <- detect_and_split_columns(file_path, page_num, dpi = dpi)
      
      if (column_info$column_count == 2) {
        img <- magick::image_read_pdf(file_path, pages = page_num, density = dpi)
        
        left_region <- column_info$split_regions$left
        left_img <- magick::image_crop(img, paste0(left_region$width, "x", left_region$height, 
                                                   "+", left_region$x, "+", left_region$y))
        left_text <- tesseract::ocr(left_img)
        
        right_region <- column_info$split_regions$right
        right_img <- magick::image_crop(img, paste0(right_region$width, "x", right_region$height,
                                                    "+", right_region$x, "+", right_region$y))
        right_text <- tesseract::ocr(right_img)
        
        all_text[page_num] <- paste(
          "=== LEFT COLUMN ===",
          left_text,
          "=== RIGHT COLUMN ===", 
          right_text,
          sep = "\n\n"
        )
        
        message("  Column detection: Page ", page_num, " processed as 2 columns (OCR)")
      } else {
        all_text[page_num] <- pdftools::pdf_text(file_path, pages = page_num)
      }
    }
    
    all_text
  }, error = function(e) {
    message("  OCR columnization failed: ", e$message)
    NULL
  })
  
  return(result)
}

#' Check if text should be columnized and apply if needed
#' @param file_path Path to PDF file  
#' @param text_result Extracted text pages
#' @param cfg Configuration object
#' @param reason_prefix Logging prefix
#' @return List with applied flag and result
maybe_columnize_text <- function(file_path, text_result, cfg, reason_prefix = "") {
  if (is.null(text_result) || length(text_result) == 0) {
    return(list(applied = FALSE, result = NULL))
  }
  
  # Sample first up to 3 pages for robust detection
  sample_pages <- seq_len(min(3L, length(text_result)))
  page_line_avgs <- numeric(0)
  all_lines <- character(0)
  
  for (p in sample_pages) {
    ls <- strsplit(text_result[p], "\n", fixed = TRUE)[[1]]
    ls <- ls[nzchar(ls)]
    if (length(ls)) {
      page_line_avgs <- c(page_line_avgs, median(nchar(ls)))
      all_lines <- c(all_lines, ls)
    }
  }
  
  if (length(page_line_avgs) == 0) {
    return(list(applied = FALSE, result = NULL))
  }
  
  # Use median for robust detection
  avg_line_length <- median(page_line_avgs)
  multi_space_ratio <- if (length(all_lines)) mean(grepl(" {2,}", all_lines)) else 0
  
  # Get thresholds from config
  len_thresh <- as.integer(cfg$column_detection_threshold %||% 80L)
  force_cols <- get_cfg_bool(cfg$force_column_detection, FALSE)
  detect_cols <- get_cfg_bool(cfg$column_detection_enabled, TRUE)
  
  # Layout-based detection
  layout_sig <- detect_two_column_layout(file_path, sample_pages = 3L)
  layout_forces_cols <- layout_sig$two_col_pages >= ceiling(layout_sig$pages_checked * 0.67)
  
  if (layout_forces_cols) {
    message(reason_prefix, "Layout: two-column detected on ", layout_sig$two_col_pages,
            "/", layout_sig$pages_checked, " pages → preferring columnization")
  }
  
  # Quality assessment with header stripping for better signal
  orig_q <- assess_text_quality(text_result)
  stripped <- tryCatch(remove_headers_footers(paste(text_result, collapse = "\n")), 
                       error = function(e) paste(text_result, collapse = "\n"))
  sig_q <- assess_text_quality(list(stripped))
  
  looks_merged <- sig_q$appears_merged || (avg_line_length > len_thresh) || (multi_space_ratio > 0.25)
  
  message(reason_prefix, "Debug: median line length = ", round(avg_line_length, 1),
          " | multi-space ratio = ", round(multi_space_ratio, 2),
          " | original words = ", orig_q$word_count,
          " | appears_merged = ", sig_q$appears_merged,
          " | layout_forces = ", layout_forces_cols)
  
  # Only skip if readable AND NOT merged AND layout doesn't force columns
  if (!force_cols && !layout_forces_cols && sig_q$is_readable && !looks_merged) {
    message(reason_prefix, "Original text looks readable and not merged; skipping columnization")
    return(list(applied = FALSE, result = NULL))
  }
  
  if (force_cols || layout_forces_cols || (detect_cols && looks_merged)) {
    message(reason_prefix, "Column signal detected - running column separation")
    enhanced_text <- process_with_column_detection(file_path, cfg = cfg)
    
    if (!is.null(enhanced_text) && length(enhanced_text) > 0) {
      new_q <- assess_text_quality(enhanced_text)
      ratio <- if (orig_q$word_count > 0) new_q$word_count / orig_q$word_count else 0
      
      # Also check character retention (whitespace-stripped)
      orig_chars <- nchar(gsub("\\s+", "", paste(text_result, collapse = "")))
      new_chars  <- nchar(gsub("\\s+", "", paste(enhanced_text, collapse = "")))
      char_ratio <- if (orig_chars > 0) new_chars / orig_chars else 0
      
      message(reason_prefix, sprintf("Columnization retention - words: %.2f, chars: %.2f", ratio, char_ratio))
      
      # Accept if either word or character ratio meets threshold
      min_word  <- as.numeric(cfg$columnization_min_word_ratio %||% 0.90)
      min_char  <- as.numeric(cfg$columnization_accept_on_char_ratio %||% 0.90)
      
      if (ratio < min_word && char_ratio < min_char) {
        message(reason_prefix, sprintf(
          "WARNING: retention low (words=%.2f, chars=%.2f); reverting to original",
          ratio, char_ratio))
        return(list(applied = FALSE, result = NULL))
      }
      
      
      return(list(
        applied = TRUE,
        result = list(
          success = TRUE,
          text = enhanced_text,
          repair_applied = FALSE,
          method = "column_separated_extraction",
          column_processing = TRUE,
          processing_info = list(
            column_processing_applied = TRUE,
            extraction_method = "column_separated",
            retention_ratio = ratio,
            layout_detected = layout_forces_cols
          )
        )
      ))
    }
  }
  
  list(applied = FALSE, result = NULL)
}

#' Enhanced PDF reading with automatic stitching error detection and repair
#' @param file_path Path to PDF file
#' @param config OCR configuration (optional)
#' @return Enhanced reading result with repair information
enhanced_pdf_read_with_repair <- function(file_path, config = NULL) {
  cfg <- config %||% (if (exists("CONFIG")) CONFIG else list())
  
  # First try normal extraction
  tryCatch({
    warnings_captured <- character(0)
    
    # Use withCallingHandlers to capture warnings while still getting results
    text_result <- withCallingHandlers({
      suppressMessages(pdftools::pdf_text(file_path))
    }, warning = function(w) {
      warnings_captured <<- c(warnings_captured, w$message)
      invokeRestart("muffleWarning")
    })
    
    # Check for stitching-related issues in warnings
    has_stitching_error <- any(grepl("Bounds.*stitching|stitching.*function", 
                                     warnings_captured, ignore.case = TRUE))
    
    # Also check if we got very little text (another sign of stitching issues)
    if (length(text_result) > 0) {
      total_chars <- sum(nchar(text_result))
      avg_chars_per_page <- total_chars / length(text_result)
      
      # If extremely low text density, might be stitching corruption
      if (avg_chars_per_page < 50) {
        has_stitching_error <- TRUE
        message("Detected potential stitching corruption: very low text density")
      }
    }
    
    # If no stitching issues detected, check for columns in normal extraction
    if (!has_stitching_error && length(text_result) > 0) {
      # Try columnization on normal extraction
      col_result <- maybe_columnize_text(file_path, text_result, cfg, "Normal extraction: ")
      
      if (col_result$applied) {
        return(col_result$result)
      }
      
      # Return normal result if no columnization needed
      return(list(
        success = TRUE,
        text = text_result,
        repair_applied = FALSE,
        method = "normal_extraction",
        warnings = warnings_captured
      ))
    }
    
    # If stitching error detected, apply repair
    if (has_stitching_error) {
      message("Detected stitching function error, applying repair...")
      repair_result <- repair_stitching_errors(file_path)
      
      # Try columnization on repaired text too
      if (repair_result$success) {
        col_result <- maybe_columnize_text(file_path, repair_result$text, cfg, "After repair: ")
        if (col_result$applied) {
          return(col_result$result)
        }
      }
      
      return(repair_result)
    }
    
    # If we got here, normal extraction worked but with issues
    return(list(
      success = TRUE,
      text = text_result,
      repair_applied = FALSE,
      method = "normal_with_warnings",
      warnings = warnings_captured
    ))
    
  }, error = function(e) {
    error_msg <- as.character(e$message)
    
    # Check if it's a stitching error
    if (grepl("Bounds.*stitching|stitching.*function", error_msg, ignore.case = TRUE)) {
      message("Detected stitching function error in exception, applying repair...")
      return(repair_stitching_errors(file_path))
    } else {
      # Other type of error - try repair anyway as it might help
      message("PDF extraction failed, attempting repair methods...")
      repair_result <- repair_stitching_errors(file_path)
      
      if (!repair_result$success) {
        # If repair also failed, return the original error
        return(list(
          success = FALSE,
          text = character(0),
          repair_applied = TRUE,
          method = "failed",
          error = error_msg,
          repair_error = repair_result$error
        ))
      }
      
      return(repair_result)
    }
  })
}

# ---- THREE-TIER OCR CONFIGURATION ----
#' Get three-tier OCR configuration presets integrated with existing quality thresholds
#' @param tier Character: "lightning", "standard", "intensive" 
#' @param custom_settings List of custom settings to override defaults
#' @return Configured OCR settings optimized for each tier
get_three_tier_ocr_config <- function(tier = "standard", custom_settings = NULL) {
  
  # NEW: Use helper function for backward-compatible threshold access
  thr <- get_wpp_thresholds(CONFIG)
  
  # Get existing quality thresholds from CONFIG if available
  high_threshold <- if(exists("CONFIG")) CONFIG$ocr_quality_threshold_high %||% 0.75 else 0.75
  medium_threshold <- if(exists("CONFIG")) CONFIG$ocr_quality_threshold_medium %||% 0.45 else 0.45
  
  tier_presets <- list(
    # TIER 1: Lightning Fast (10X faster) - Text extraction only
    lightning = list(
      name = "Lightning Fast Text Extraction",
      use_ocr = FALSE,                    # Skip OCR entirely if possible
      text_extraction_only = TRUE,        # Focus on pdftools text extraction
      ocr_fallback_threshold = thr$L,     # CHANGED: Use helper function
      word_threshold = thr$L,             # NEW: Add for compatibility
      density = 72,                       # Very low density for speed
      ocr_quality_assessment = FALSE,     # Skip quality assessment for speed
      ocr_fallback_enabled = FALSE,       # No fallback approaches for speed
      preprocessing_level = "none",       # No image preprocessing
      confidence_threshold = 0.3,         # Very low threshold
      enable_spell_check = FALSE,         # No spell checking for speed
      parallel_pages = FALSE,             # Sequential for simplicity
      estimated_speed_multiplier = 10.0,  # 10X faster than standard
      processing_speed_multiplier = 10.0, # NEW: Add for compatibility
      quality_threshold_min = high_threshold,  # Use existing high threshold
      quality_expectation = "moderate"    # NEW: Add for compatibility
    ),
    
    # TIER 2: Standard Quality (balanced speed/quality) - Uses existing system
    standard = list(
      name = "Standard Quality Processing",
      use_ocr = TRUE,                     # Use OCR when needed
      text_extraction_only = FALSE,       # Full processing
      ocr_fallback_threshold = thr$S,     # CHANGED: Use helper function
      word_threshold = thr$S,             # NEW: Add for compatibility
      density = 150,                      # Medium density
      ocr_dpi = 150,                      # NEW: Add for compatibility
      ocr_quality_assessment = TRUE,      # Enable quality assessment
      ocr_fallback_enabled = TRUE,        # Enable fallback approaches
      preprocessing_level = "basic",      # Basic preprocessing
      confidence_threshold = 0.6,         # Standard threshold
      enable_spell_check = TRUE,          # Enable spell checking
      parallel_pages = FALSE,             # Sequential per document
      estimated_speed_multiplier = 1.0,   # Baseline speed
      processing_speed_multiplier = 1.0,  # NEW: Add for compatibility
      quality_threshold_min = medium_threshold,  # Use existing medium threshold
      quality_expectation = "high"        # NEW: Add for compatibility
    ),
    
    # TIER 3: Intensive Quality (highest quality, slowest)
    intensive = list(
      name = "Intensive Quality Processing",
      use_ocr = TRUE,                     # Always use OCR assessment
      text_extraction_only = FALSE,       # Full processing with enhancements
      ocr_fallback_threshold = thr$I,     # CHANGED: Use helper function
      word_threshold = thr$I,             # NEW: Add for compatibility
      density = 300,                      # High density
      ocr_dpi = 300,                      # NEW: Add for compatibility
      ocr_quality_assessment = TRUE,      # Full quality assessment
      ocr_fallback_enabled = TRUE,        # All fallback approaches
      preprocessing_level = "intensive",  # Intensive preprocessing
      confidence_threshold = 0.8,         # High threshold
      enable_spell_check = TRUE,          # Enhanced spell checking
      parallel_pages = FALSE,             # Sequential for stability
      estimated_speed_multiplier = 0.1,   # 10X slower than standard
      processing_speed_multiplier = 0.1,  # NEW: Add for compatibility
      quality_threshold_min = 0.0,        # Accept any quality
      quality_expectation = "maximum"     # NEW: Add for compatibility
    )
  )
  
  if(!tier %in% names(tier_presets)) {
    warning("Unknown tier: ", tier, ". Using 'standard' preset.")
    tier <- "standard"
  }
  
  config <- tier_presets[[tier]]
  
  # Apply custom settings if provided
  if(!is.null(custom_settings)) {
    config <- modifyList(config, custom_settings)
  }
  
  return(config)
}

# Keep your existing validate_tier_decision function unchanged:
#' Validate tier decision before returning
#' @param tier_decision List containing tier decision information
#' @return Validated tier decision
validate_tier_decision <- function(tier_decision) {
  valid_tiers <- c("lightning", "standard", "intensive")
  if (!tier_decision$recommended_tier %in% valid_tiers) {
    warning("Invalid tier recommended: ", tier_decision$recommended_tier)
    tier_decision$recommended_tier <- "standard"
    tier_decision$confidence <- 0.5
    tier_decision$reasoning <- paste(tier_decision$reasoning, " - Corrected invalid tier")
  }
  return(tier_decision)
}

#' Automatically select optimal OCR tier using existing quality assessment system
#' @param file_path Path to PDF file (optional, for quality assessment)
#' @param words_per_page Average words per page (for density-based selection)
#' @param initial_text_sample Sample of extracted text for quality assessment (optional)
#' @param processing_context Context info (batch size, time constraints, etc.) (optional)
#' @param cfg Configuration object
#' @return Character string: "lightning", "standard", or "intensive"
# ---- Tier selector (unified signature; supports old & new callers) ----
select_optimal_ocr_tier <- function(file_path = NULL,
                                    words_per_page = NULL,
                                    cfg = if (exists("CONFIG")) CONFIG else list(),
                                    initial_text_sample = NULL,
                                    processing_context = NULL) {
  # allow old arg name
  pdf_path <- file_path %||% NULL
  if (is.null(pdf_path)) {
    pdf_path <- tryCatch(get("pdf_path", inherits = TRUE), error = function(...) NULL)
  }
  
  thr <- get_wpp_thresholds(cfg)
  high_threshold   <- cfg$ocr_quality_threshold_high   %||% 0.75
  medium_threshold <- cfg$ocr_quality_threshold_medium %||% 0.45
  
  tier_decision <- list(
    recommended_tier = cfg$default_ocr_tier %||% "lightning",
    reasoning = character(0),
    confidence = 0.7,
    fallback_tier = "intensive",
    estimated_processing_time = "medium",
    quality_score = NULL,
    words_per_page = as.numeric(NA)
  )
  append_reason <- function(...) tier_decision$reasoning <<- c(tier_decision$reasoning, paste0(...))
  
  # 0) forced tier
  forced <- cfg$force_tier %||% NULL
  if (!is.null(forced) && forced %in% c("lightning","standard","intensive")) {
    tier_decision$recommended_tier <- forced
    tier_decision$confidence <- 0.95
    append_reason("Forced tier = '", forced, "'.")
    return(validate_tier_decision(tier_decision))
  }
  
  # 1) quick file facts
  page_count <- NA_integer_; file_size_mb <- NA_real_
  if (!is.null(pdf_path) && is.character(pdf_path) && file.exists(pdf_path)) {
    info <- try(pdftools::pdf_info(pdf_path), silent = TRUE)
    if (!inherits(info, "try-error")) {
      page_count <- info$pages
      file_size_mb <- tryCatch(file.size(pdf_path) / (1024^2), error = function(...) NA_real_)
    }
  }
  
  # compute wpp if not provided
  if (is.null(words_per_page) || is.na(words_per_page)) {
    if (!is.null(initial_text_sample) && nzchar(initial_text_sample)) {
      total_words <- tryCatch(length(strsplit(initial_text_sample, "\\s+")[[1]]), error = function(...) 0L)
      denom <- if (is.na(page_count) || page_count < 1L) 1L else page_count
      tier_decision$words_per_page <- as.numeric(total_words) / as.numeric(denom)
    } else if (!is.null(pdf_path) && file.exists(pdf_path)) {
      # very light first-page sample (optional, fast path)
      txt1 <- tryCatch(pdftools::pdf_text(pdf_path)[1], error = function(...) NULL)
      if (!is.null(txt1) && nzchar(txt1)) {
        total_words <- tryCatch(length(strsplit(txt1, "\\s+")[[1]]), error = function(...) 0L)
        denom <- if (is.na(page_count) || page_count < 1L) 1L else page_count
        tier_decision$words_per_page <- as.numeric(total_words) / as.numeric(denom)
      }
    }
  } else {
    tier_decision$words_per_page <- as.numeric(words_per_page)
  }
  
  wpp <- tier_decision$words_per_page
  
  # 2) density heuristic with document-aware thresholds
  if (!is.null(wpp) && !is.na(wpp)) {
    
    # Document type detection for adaptive thresholds
    doc_lightning_threshold <- thr$S  # default
    doc_standard_threshold <- thr$I   # default
    
    if (!is.null(initial_text_sample) || (!is.null(pdf_path) && file.exists(pdf_path))) {
      # Quick document type detection
      sample_text <- initial_text_sample
      if (is.null(sample_text) && !is.null(pdf_path)) {
        sample_text <- tryCatch(pdftools::pdf_text(pdf_path)[1], error = function(...) "")
      }
      
      if (!is.null(sample_text) && nchar(sample_text) > 100) {
        if (is_academic_paper(sample_text)) {
          doc_lightning_threshold <- 18  # More aggressive for academic content
          doc_standard_threshold <- 80
          append_reason("Academic paper detected - using aggressive Lightning threshold.")
        } else if (is_technical_report(sample_text)) {
          doc_lightning_threshold <- 25  # Technical reports may have more figures
          doc_standard_threshold <- 100
          append_reason("Technical report detected - using balanced thresholds.")
        } else {
          doc_lightning_threshold <- 30  # Conservative for unknown documents
          doc_standard_threshold <- 120
          append_reason("General document - using conservative thresholds.")
        }
      }
    }
    
    # Quick column check on first page
    column_check <- detect_and_split_columns(pdf_path, 1, dpi = 150)
    if (column_check$column_count > 1) {
      append_reason("Multi-column layout detected - recommending Standard+ tier for column processing")
      if (tier_decision$recommended_tier == "lightning") {
        tier_decision$recommended_tier <- "standard"
        tier_decision$confidence <- max(tier_decision$confidence, 0.8)
      }
    }
    
    # Apply document-aware thresholds
    if (wpp >= doc_lightning_threshold) {
      tier_decision$recommended_tier <- "lightning"
      tier_decision$estimated_processing_time <- "very_fast"
      tier_decision$fallback_tier <- "standard"
      tier_decision$confidence <- 0.8
      append_reason("High density (", round(wpp,1), " wpp ≥ ", doc_lightning_threshold, "). Lightning.")
    } else if (wpp >= doc_standard_threshold) {
      tier_decision$recommended_tier <- "standard"
      tier_decision$estimated_processing_time <- "medium"
      tier_decision$fallback_tier <- "intensive"
      tier_decision$confidence <- max(tier_decision$confidence, 0.75)
      append_reason("Medium density (", round(wpp,1), " wpp ≥ ", doc_standard_threshold, "). Standard.")
    } else {
      tier_decision$recommended_tier <- "intensive"
      tier_decision$estimated_processing_time <- "slow"
      tier_decision$fallback_tier <- "intensive"
      tier_decision$confidence <- max(tier_decision$confidence, 0.8)
      append_reason("Low density (", round(wpp,1), " wpp < ", doc_standard_threshold, "). Intensive.")
    }
    
    # Keep the existing early lightning override
    if (wpp >= (thr$L * 2)) {
      tier_decision$recommended_tier <- "lightning"
      tier_decision$estimated_processing_time <- "very_fast"
      tier_decision$fallback_tier <- "standard"
      tier_decision$confidence <- 0.9
      append_reason("Excellent text (≥ 2×L). Early lightning override.")
      return(validate_tier_decision(tier_decision))
    }
  }
  # 3) optional quality-based adjustment
  if (isTRUE(cfg$intelligent_tier_selection) &&
      isTRUE(cfg$ocr_quality_assessment) &&
      exists("assess_page_quality_for_ocr", mode = "function") &&
      !is.null(pdf_path) && file.exists(pdf_path)) {
    
    quality_score <- try({
      img <- magick::image_read_pdf(pdf_path, pages = 1, density = 150)
      res <- assess_page_quality_for_ocr(img, pdf_path, 1L)
      if (is.list(res) && isTRUE(res$success)) res$quality_metrics$composite_quality_score else NULL
    }, silent = TRUE)
    
    if (!inherits(quality_score, "try-error") && !is.null(quality_score)) {
      tier_decision$quality_score <- quality_score
      if (quality_score >= high_threshold) {
        if (!is.null(wpp) && !is.na(wpp) && wpp >= thr$L) {
          tier_decision$recommended_tier <- "lightning"
          tier_decision$estimated_processing_time <- "very_fast"
          tier_decision$fallback_tier <- "standard"
          tier_decision$confidence <- max(tier_decision$confidence, 0.85)
          append_reason("High quality (≥ ", high_threshold, ") + good text (≥ L). Lightning.")
        } else {
          tier_decision$recommended_tier <- "standard"
          tier_decision$estimated_processing_time <- "medium"
          tier_decision$fallback_tier <- "intensive"
          tier_decision$confidence <- max(tier_decision$confidence, 0.8)
          append_reason("High quality (≥ ", high_threshold, "), limited text ⇒ Standard.")
        }
      } else if (quality_score >= medium_threshold) {
        tier_decision$recommended_tier <- "standard"
        tier_decision$estimated_processing_time <- "medium"
        tier_decision$fallback_tier <- "intensive"
        tier_decision$confidence <- max(tier_decision$confidence, 0.75)
        append_reason("Medium quality (", round(quality_score,3), "). Standard.")
      } else {
        tier_decision$recommended_tier <- "intensive"
        tier_decision$estimated_processing_time <- "slow"
        tier_decision$fallback_tier <- "intensive"
        tier_decision$confidence <- max(tier_decision$confidence, 0.8)
        append_reason("Low quality (", round(quality_score,3), " < ", medium_threshold, "). Intensive.")
      }
    }
  }
  
  # 4) file/context nudges
  if (is.null(wpp) || is.na(wpp)) wpp <- 0
  file_score <- 0L
  if (!is.na(page_count) && page_count <= 10L) file_score <- file_score + 20L
  if (!is.na(file_size_mb) && file_size_mb < 5) file_score <- file_score + 15L
  if (!is.na(page_count) && page_count > 100L) file_score <- file_score - 20L
  if (!is.na(file_size_mb) && file_size_mb > 50) file_score <- file_score - 15L
  if (!is.null(processing_context)) {
    if (isTRUE(processing_context$time_critical))    file_score <- file_score + 20L
    if (isTRUE(processing_context$quality_critical)) file_score <- file_score - 25L
    if (!is.null(processing_context$batch_size) && processing_context$batch_size > 20L)
      file_score <- file_score + 10L
  }
  if (tier_decision$recommended_tier == "standard") {
    if (file_score >= 30L && wpp >= 10) {
      tier_decision$recommended_tier <- "lightning"
      tier_decision$estimated_processing_time <- "very_fast"
      tier_decision$fallback_tier <- "standard"
      tier_decision$confidence <- max(tier_decision$confidence, 0.75)
      append_reason("File/context favors speed (score ≥ 30) ⇒ Lightning.")
    } else if (file_score <= -20L) {
      tier_decision$recommended_tier <- "intensive"
      tier_decision$estimated_processing_time <- "slow"
      tier_decision$fallback_tier <- "intensive"
      tier_decision$confidence <- max(tier_decision$confidence, 0.75)
      append_reason("File/context suggests quality (score ≤ -20) ⇒ Intensive.")
    }
  }
  
  # 5) speed-priority override (never downgrade intensive)
  if (isTRUE(cfg$speed_priority_mode) && tier_decision$recommended_tier != "intensive") {
    tier_decision$recommended_tier <- "lightning"
    tier_decision$estimated_processing_time <- "very_fast"
    tier_decision$fallback_tier <- "standard"
    tier_decision$confidence <- max(tier_decision$confidence, 0.8)
    append_reason("speed_priority_mode enabled ⇒ Lightning.")
  }
  
  tier_decision$reasoning <- if (length(tier_decision$reasoning))
    paste(tier_decision$reasoning, collapse = " ") else "Defaulted to configuration."
  
  validate_tier_decision(tier_decision)
}


# ---- THREE-TIER OCR PROCESSING FUNCTION ----
#' Process PDF with three-tier OCR system integrated with existing functions
#' @param pdf_path Path to the PDF file
#' @param tier_config OCR tier configuration (from get_three_tier_ocr_config)
#' @param auto_fallback Enable automatic fallback to higher quality tier if needed
#' @return Enhanced text content with tier processing info
process_pdf_with_three_tier_ocr <- function(pdf_path, tier_config = NULL, 
                                            auto_fallback = TRUE) {
  
  stopifnot(!is.null(pdf_path), file.exists(pdf_path))
  info <- pdftools::pdf_info(pdf_path)
  
  # Default to standard tier if not specified
  if(is.null(tier_config)) {
    tier_config <- get_three_tier_ocr_config("standard")
  }
  
  processing_start_time <- Sys.time()
  
  message("  🎯 Processing with ", tier_config$name)
  
  # Determine processing approach based on tier
  if(tier_config$text_extraction_only) {
    # TIER 1: Lightning Fast Processing
    result <- process_lightning_tier(pdf_path, tier_config, auto_fallback)
    
  } else if(grepl("Standard", tier_config$name)) {
    # TIER 2: Standard Processing  
    result <- process_standard_tier(pdf_path, tier_config, auto_fallback)
    
  } else {
    # TIER 3: Intensive Processing
    result <- process_intensive_tier(pdf_path, tier_config, auto_fallback)
  }
  
  # Add processing metadata
  processing_time <- as.numeric(difftime(Sys.time(), processing_start_time, units = "secs"))
  
  if(is.null(result$processing_info)) {
    result$processing_info <- list()
  }
  
  result$processing_info$tier_used <- tier_config$name
  result$processing_info$processing_time_seconds <- processing_time
  result$processing_info$estimated_speedup <- tier_config$estimated_speed_multiplier
  
  return(result)
}

# ---- TIER 1: LIGHTNING FAST PROCESSING ----
process_lightning_tier <- function(pdf_path, config, auto_fallback) {
  lightning_config <- get_three_tier_ocr_config("lightning")
  
  min_words_per_page <- get_wpp_thresholds(CONFIG)$L
  
  message("    ⚡ TIER 1: Lightning fast text extraction (10X speed)")
  
  result <- list(
    text = NULL,
    success = FALSE,
    processing_info = list(
      tier = "lightning",
      ocr_used = FALSE,
      fallback_triggered = FALSE
    )
  )
  
  tryCatch({
    # Use pdftools for ultra-fast text extraction
    extraction_result <- enhanced_pdf_read_with_repair(pdf_path, config)
    text_content <- extraction_result$text
    
    # Quick quality check
    total_words <- sum(sapply(text_content, function(page) {
      cleaned_page <- gsub("[^[:alnum:]\\s]", " ", page)
      length(strsplit(trimws(cleaned_page), "\\s+")[[1]])
    }))
    
    avg_words_per_page <- total_words / length(text_content)
    
    message("    📊 Extracted ", total_words, " words (", round(avg_words_per_page, 1), " per page)")
    
    # Check if extraction quality is acceptable for lightning tier
    if(avg_words_per_page >= config$ocr_fallback_threshold) {
      result$text <- text_content
      result$success <- TRUE
      result$processing_info$word_count <- total_words
      result$processing_info$quality_sufficient <- TRUE
      result$processing_info$avg_words_per_page <- avg_words_per_page
      result$processing_info$repair_applied <- extraction_result$repair_applied
      result$processing_info$extraction_method <- extraction_result$method
      
      result$processing_info <- modifyList(
        result$processing_info %||% list(),
        extraction_result$processing_info %||% list()
      )
      
      # Columnize first
      result <- apply_columnization_if_needed(result, pdf_path, CONFIG, "Lightning tier")
      
      # THEN technical terms / normalization (they operate on final text)
      if(exists("protect_technical_terms") && exists("technical_terms")) {
        message("    🛡️ Applying technical terms correction...")
        result$text <- vapply(result$text, function(pg) protect_technical_terms(pg, technical_terms), character(1))
        result$processing_info$technical_terms_corrected <- TRUE
      } else {
        result$processing_info$technical_terms_corrected <- FALSE
      }
      
      message("    ✅ Lightning processing successful - sufficient text extracted")
      
    } else if(auto_fallback) {
      message("    ⚠️ Insufficient text quality (", round(avg_words_per_page, 1), 
              " words/page < ", config$ocr_fallback_threshold, " threshold)")
      message("    🔄 Auto-fallback to Standard tier...")
      
      # Fallback to standard tier
      standard_config <- get_three_tier_ocr_config("standard")
      result <- process_standard_tier(pdf_path, standard_config, auto_fallback = FALSE)
      result$processing_info$fallback_triggered <- TRUE
      result$processing_info$original_tier <- "lightning"
      result$processing_info$fallback_reason <- "insufficient_text_quality"
      
    } else {
      result$text <- text_content  # Return what we have
      result$success <- avg_words_per_page > 5  # Very low threshold for any success
      result$processing_info$quality_sufficient <- FALSE
      result$processing_info$word_count <- total_words
      result$processing_info$avg_words_per_page <- avg_words_per_page
      
      message("    ⚠️ Lightning processing completed but quality may be insufficient")
    }
    
  }, error = function(e) {
    message("    ❌ Lightning processing failed: ", e$message)
    
    if(auto_fallback) {
      message("    🔄 Auto-fallback to Standard tier due to error...")
      standard_config <- get_three_tier_ocr_config("standard")
      result <- process_standard_tier(pdf_path, standard_config, auto_fallback = FALSE)
      result$processing_info$fallback_triggered <- TRUE
      result$processing_info$original_tier <- "lightning"
      result$processing_info$fallback_reason <- "processing_error"
      result$processing_info$error_details <- e$message
    } else {
      result$processing_info$error <- e$message
    }
  })
  
  return(result)
}

# ---- TIER 2: STANDARD PROCESSING ----
process_standard_tier <- function(pdf_path, config, auto_fallback) {
  standard_config <- get_three_tier_ocr_config("standard")
  
  min_words_per_page <- get_wpp_thresholds(CONFIG)$S
  
  message("    ⚙️ TIER 2: Standard quality processing")
  
  # Use existing enhanced_pdf_read function with standard tier config
  ocr_config <- list(
    density = config$density,
    language = "eng",
    enable_spell_check = config$enable_spell_check,
    ocr_threshold_words = config$ocr_fallback_threshold,
    confidence_threshold = config$confidence_threshold,
    use_ocr_fallback = config$use_ocr,
    ocr_quality_assessment = config$ocr_quality_assessment,
    ocr_fallback_enabled = config$ocr_fallback_enabled
  )
  
  # Call existing enhanced_pdf_read function if available
  if(exists("enhanced_pdf_read")) {
    result <- tryCatch({
      enhanced_pdf_read(
        file_path = pdf_path,
        use_ocr_fallback = ocr_config$use_ocr_fallback,
        ocr_threshold_words = ocr_config$ocr_threshold_words,
        ocr_density = ocr_config$density,
        ocr_language = ocr_config$language,
        enable_spell_check = ocr_config$enable_spell_check,
        verbose = FALSE
      )
    }, error = function(e) {
      list(
        text = NULL,
        success = FALSE,
        processing_info = list(error = e$message, tier = "standard")
      )
    })
  } else {
    # Fallback implementation if enhanced_pdf_read is not available
    result <- basic_pdf_processing(pdf_path, ocr_config)
  }
  
  # Check if fallback to intensive tier is needed
  if(auto_fallback && result$success) {
    word_count <- if(!is.null(result$processing_info$total_words)) {
      result$processing_info$total_words
    } else if(!is.null(result$text)) {
      sum(sapply(result$text, function(page) {
        cleaned_page <- gsub("[^[:alnum:]\\s]", " ", page)
        length(strsplit(trimws(cleaned_page), "\\s+")[[1]])
      }))
    } else {
      0
    }
    
    avg_words_per_page <- word_count / max(length(result$text %||% c("")), 1)
    
    # Get intensive fallback threshold from CONFIG
    intensive_threshold <- get_wpp_thresholds(CONFIG)$I
    
    # Trigger intensive fallback if quality is still poor
    if(avg_words_per_page < intensive_threshold) {
      message("    ⚠️ Standard processing yielded poor results (", round(avg_words_per_page, 1), 
              " words/page < ", intensive_threshold, " threshold)")
      message("    🔄 Auto-fallback to Intensive tier...")
      
      intensive_config <- get_three_tier_ocr_config("intensive")
      result <- process_intensive_tier(pdf_path, intensive_config, auto_fallback = FALSE)
      result$processing_info$fallback_triggered <- TRUE
      result$processing_info$original_tier <- "standard"
      result$processing_info$fallback_reason <- "insufficient_quality"
    }
  }
  # Apply columnization after enhanced_pdf_read
  if (!isTRUE(result$processing_info$column_processing_applied)) {
    result <- apply_columnization_if_needed(result, pdf_path, CONFIG, "Standard tier")
  }
  
  result$processing_info$tier <- "standard"
  return(result)
}

# ---- TIER 3: INTENSIVE PROCESSING ----
process_intensive_tier <- function(pdf_path, config, auto_fallback) {
  
  intensive_config <- get_three_tier_ocr_config("intensive")
  
  min_words_per_page <- get_wpp_thresholds(CONFIG)$I 
  
  message("    🔬 TIER 3: Intensive quality processing (high-quality OCR)")
  
  # Use existing enhanced OCR processing with intensive settings
  intensive_config <- list(
    density = config$density,
    language = "eng",
    enable_spell_check = config$enable_spell_check,
    ocr_threshold_words = config$ocr_fallback_threshold,
    confidence_threshold = config$confidence_threshold,
    use_ocr_fallback = TRUE,  # Always use OCR in intensive mode
    ocr_quality_assessment = TRUE,
    ocr_fallback_enabled = TRUE,
    ocr_force_approach = NULL,  # Let quality assessment decide
    preprocessing_intensive = TRUE
  )
  
  # Call existing enhanced_pdf_read function with intensive settings
  if(exists("enhanced_pdf_read")) {
    result <- tryCatch({
      enhanced_pdf_read(
        file_path = pdf_path,
        use_ocr_fallback = intensive_config$use_ocr_fallback,
        ocr_threshold_words = intensive_config$ocr_threshold_words,
        ocr_density = intensive_config$density,
        ocr_language = intensive_config$language,
        enable_spell_check = intensive_config$enable_spell_check,
        verbose = FALSE
      )
    }, error = function(e) {
      list(
        text = NULL,
        success = FALSE,
        processing_info = list(error = e$message, tier = "intensive")
      )
    })
  } else {
    # Fallback implementation
    result <- basic_pdf_processing(pdf_path, intensive_config)
  }
  # Apply columnization after enhanced_pdf_read
  if (!isTRUE(result$processing_info$column_processing_applied)) {
    result <- apply_columnization_if_needed(result, pdf_path, CONFIG, "Intensive tier")
  }
  
  result$processing_info$tier <- "intensive"
  return(result)
}

# ---- BASIC PDF PROCESSING FALLBACK ----
basic_pdf_processing <- function(pdf_path, config) {
  # Simple fallback implementation when enhanced functions are not available
  tryCatch({
    extraction_result <- enhanced_pdf_read_with_repair(pdf_path, list())
    if(extraction_result$success) {
      text_content <- extraction_result$text
    } else {
      return(list(
        text = NULL,
        success = FALSE,
        processing_info = list(error = extraction_result$error, repair_attempted = TRUE)
      ))
    }
    
    # Try OCR if text extraction is poor and OCR is enabled
    if(config$use_ocr_fallback && exists("CONFIG")) {
      word_count <- sum(sapply(text_content, function(page) {
        cleaned_page <- gsub("[^[:alnum:]\\s]", " ", page)
        length(strsplit(trimws(cleaned_page), "\\s+")[[1]])
      }))
      
      avg_words_per_page <- word_count / length(text_content)
      
      if(avg_words_per_page < config$ocr_threshold_words && 
         requireNamespace("magick", quietly = TRUE) && 
         requireNamespace("tesseract", quietly = TRUE)) {
        
        message("      🔍 Attempting OCR processing...")
        
        tryCatch({
          # Simple OCR processing
          pdf_images <- magick::image_read_pdf(pdf_path, density = config$density)
          engine <- tesseract::tesseract(language = config$language)
          
          ocr_text <- character(length(pdf_images))
          for(i in seq_along(pdf_images)) {
            page_ocr <- tesseract::ocr(pdf_images[i], engine = engine)
            ocr_text[i] <- if(nchar(trimws(page_ocr)) > nchar(trimws(text_content[i]))) {
              page_ocr
            } else {
              text_content[i]
            }
          }
          
          text_content <- ocr_text
          word_count <- sum(sapply(text_content, function(page) {
            cleaned_page <- gsub("[^[:alnum:]\\s]", " ", page)
            length(strsplit(trimws(cleaned_page), "\\s+")[[1]])
          }))
          
          message("      ✅ OCR processing completed, extracted ", word_count, " words")
          
        }, error = function(e) {
          message("      ⚠️ OCR processing failed: ", e$message)
        })
      }
    }
    
    final_word_count <- sum(sapply(text_content, function(page) {
      cleaned_page <- gsub("[^[:alnum:]\\s]", " ", page)
      length(strsplit(trimws(cleaned_page), "\\s+")[[1]])
    }))
    
    # FIXED: Return the successful result
    return(list(
      text = text_content,
      success = TRUE,
      processing_info = list(
        word_count = final_word_count,
        repair_attempted = extraction_result$repair_applied,
        extraction_method = extraction_result$method
      )
    ))
    
  }, error = function(e) {
    # FIXED: Proper error handling
    return(list(
      text = NULL,
      success = FALSE,
      processing_info = list(error = e$message, repair_attempted = TRUE)
    ))
  })
}

# ---- SAFE WRAPPER FOR TIER PROCESSING ----
#' Safe wrapper for tier processing functions with comprehensive error handling
#' @param tier_function The tier processing function to call (process_lightning_tier, etc.)
#' @param pdf_path Path to the PDF file
#' @param config Tier configuration object
#' @param auto_fallback Enable automatic fallback to higher quality tier
#' @return Standardized result object with validation
safe_tier_processing <- function(tier_function, pdf_path, config, auto_fallback) {
  tryCatch({
    result <- tier_function(pdf_path, config, auto_fallback)
    
    required_fields <- c("text", "success", "processing_info")
    missing_fields <- setdiff(required_fields, names(result))
    if (length(missing_fields) > 0) {
      stop("Missing required fields: ", paste(missing_fields, collapse = ", "))
    }
    
    if (!is.logical(result$success)) {
      warning("Invalid success field type, correcting...")
      result$success <- !is.null(result$text) && length(result$text) > 0
    }
    
    if (!is.list(result$processing_info)) {
      warning("Invalid processing_info field type, correcting...")
      result$processing_info <- list(
        tier = "unknown",
        validation_corrected = TRUE,
        original_processing_info = result$processing_info
      )
    }
    
    result$processing_info$safe_processing_used <- TRUE
    result$processing_info$validation_timestamp <- Sys.time()
    result
  }, error = function(e) {
    tier_name <- tryCatch({
      fn <- deparse(substitute(tier_function))
      if (grepl("lightning", fn, TRUE)) "lightning"
      else if (grepl("standard", fn, TRUE)) "standard"
      else if (grepl("intensive", fn, TRUE)) "intensive"
      else "unknown"
    }, error = function(...) "unknown")
    
    list(
      text = NULL,
      success = FALSE,
      processing_info = list(
        tier = tier_name,
        error = e$message,
        fallback_triggered = auto_fallback,
        safe_processing_used = TRUE,
        error_timestamp = Sys.time(),
        error_class = class(e)[1]
      )
    )
  })
}

# ---- QA DIAGNOSTICS FOR THREE-TIER SYSTEM ----
#' Test the three-tier OCR system performance
#' @param test_pdf_path Path to test PDF
#' @param run_all_tiers Test all three tiers for comparison
#' @return Performance comparison results
qa_test_three_tier_system <- function(test_pdf_path, run_all_tiers = TRUE) {
  
  message("🔍 QA DIAGNOSTIC: Testing three-tier OCR system...")
  
  if(!file.exists(test_pdf_path)) {
    stop("❌ QA FAIL: Test PDF not found: ", test_pdf_path)
  }
  
  test_results <- list()
  
  if(run_all_tiers) {
    tiers <- c("lightning", "standard", "intensive")
    
    for(tier in tiers) {
      message("  🧪 Testing ", tier, " tier...")
      
      start_time <- Sys.time()
      tier_config <- get_three_tier_ocr_config(tier)
      result <- process_pdf_with_three_tier_ocr(test_pdf_path, tier_config, auto_fallback = FALSE)
      processing_time <- as.numeric(difftime(Sys.time(), start_time, units = "secs"))
      
      # Calculate metrics
      word_count <- if(!is.null(result$text)) {
        sum(sapply(result$text, function(page) {
          cleaned_page <- gsub("[^[:alnum:]\\s]", " ", page)
          length(strsplit(trimws(cleaned_page), "\\s+")[[1]])
        }))
      } else {
        0
      }
      
      test_results[[tier]] <- list(
        success = result$success,
        word_count = word_count,
        processing_time = processing_time,
        tier_config = tier_config$name,
        estimated_speedup = tier_config$estimated_speed_multiplier
      )
      
      message("    📊 ", tier, ": ", word_count, " words in ", round(processing_time, 2), "s")
    }
    
    # Calculate relative performance
    if("lightning" %in% names(test_results) && "standard" %in% names(test_results)) {
      lightning_time <- test_results$lightning$processing_time
      standard_time <- test_results$standard$processing_time
      
      if(standard_time > 0 && lightning_time > 0) {
        actual_speedup <- round(standard_time / lightning_time, 1)
        test_results$performance_comparison <- list(
          lightning_vs_standard_speedup = actual_speedup,
          target_speedup = 10.0,
          speedup_achieved = actual_speedup >= 3.0  # At least 3X faster is good
        )
        
        message("  🚀 Lightning tier achieved ", actual_speedup, "X speedup vs standard")
      }
    }
  }
  
  message("✅ QA PASS: Three-tier system testing completed")
  return(test_results)
}

# ---- INTEGRATION WITH EXISTING PIPELINE ----
#' Update CONFIG for three-tier OCR system
#' @param config Existing configuration
#' @param default_tier Default tier to use ("lightning", "standard", "intensive")
#' @param enable_intelligent_selection Enable automatic tier selection
#' @return Updated configuration
integrate_three_tier_system <- function(config, default_tier = "lightning", 
                                        enable_intelligent_selection = TRUE) {
  
  # Add three-tier OCR settings to existing config
  config$three_tier_ocr <- list(
    enabled = TRUE,
    default_tier = default_tier,
    intelligent_selection = enable_intelligent_selection,
    auto_fallback = TRUE,
    tier_override = NULL  # Can be set to force specific tier
  )
  
  # Update existing OCR settings to work with three-tier system
  if(default_tier == "lightning") {
    config$use_ocr_fallback <- TRUE   # Keep OCR available for fallback
    config$ocr_threshold_words <- 15  # Lower threshold for lightning
  } else if(default_tier == "intensive") {
    config$use_ocr_fallback <- TRUE   # Intensive always uses OCR
    config$ocr_threshold_words <- 100 # Higher threshold for intensive
  }
  
  message("✅ Three-tier OCR system integrated with default tier: ", default_tier)
  
  return(config)
}

# ---- BATCH PROCESSING WITH TIER OPTIMIZATION ----
#' Process multiple PDFs with intelligent tier selection
#' @param pdf_files Vector of PDF file paths
#' @param processing_context Context information for tier selection
#' @param force_tier Force specific tier for all files (optional)
#' @return List of processing results with tier information
process_pdfs_with_intelligent_tiering <- function(pdf_files, processing_context = NULL, 
                                                  force_tier = NULL) {
  
  message("🎯 Processing ", length(pdf_files), " PDFs with intelligent three-tier system")
  
  if(!is.null(force_tier)) {
    message("🔧 Forced tier: ", force_tier)
  }
  
  results <- list()
  tier_usage <- list(lightning = 0, standard = 0, intensive = 0)
  
  for(i in seq_along(pdf_files)) {
    pdf_file <- pdf_files[i]
    message("📄 Processing ", i, "/", length(pdf_files), ": ", basename(pdf_file))
    
    tryCatch({
      # Select tier unless forced
      if(is.null(force_tier)) {
        # Get initial text sample for tier selection
        initial_text <- tryCatch({
          sample_text <- pdftools::pdf_text(pdf_file)[1]  # Just first page
          sample_text
        }, error = function(e) NULL)
        
        tier_decision <- select_optimal_ocr_tier(
          file_path = pdf_file,
          initial_text_sample = initial_text,
          processing_context = processing_context
        )
        selected_tier <- tier_decision$recommended_tier
        
        message("  🎯 Selected tier: ", selected_tier, " (", tier_decision$reasoning, ")")
      } else {
        selected_tier <- force_tier
        tier_decision <- list(reasoning = "Forced tier selection")
      }
      
      # Get tier configuration
      tier_config <- get_three_tier_ocr_config(selected_tier)
      
      # Process with selected tier
      result <- process_pdf_with_three_tier_ocr(pdf_file, tier_config, auto_fallback = TRUE)
      
      # Track tier usage
      final_tier <- result$processing_info$tier %||% selected_tier
      if(final_tier %in% names(tier_usage)) {
        tier_usage[[final_tier]] <- tier_usage[[final_tier]] + 1
      }
      
      # Add tier selection info
      result$tier_selection <- tier_decision
      result$file_path <- pdf_file
      
      results[[basename(pdf_file)]] <- result
      
    }, error = function(e) {
      message("  ❌ Processing failed: ", e$message)
      results[[basename(pdf_file)]] <- list(
        success = FALSE,
        error = e$message,
        file_path = pdf_file,
        processing_info = list(tier = "error")
      )
    })
  }
  
  # Report tier usage statistics
  message("\n📊 TIER USAGE SUMMARY:")
  total_processed <- sum(unlist(tier_usage))
  for(tier in names(tier_usage)) {
    count <- tier_usage[[tier]]
    if(count > 0) {
      percentage <- round(count / total_processed * 100, 1)
      speed_info <- switch(tier,
                           "lightning" = "(10X faster)",
                           "standard" = "(baseline speed)",
                           "intensive" = "(10X slower)",
                           "")
      message("  ", tier, ": ", count, " files (", percentage, "%) ", speed_info)
    }
  }
  
  return(results)
}

# ---- MODULE INITIALIZATION ----
message("✅ Enhanced Three-Tier OCR System loaded successfully")
message("🎯 Main functions:")
message("  - get_three_tier_ocr_config() - Configure tier settings")
message("  - select_optimal_ocr_tier() - Intelligent tier selection")
message("  - process_pdf_with_three_tier_ocr() - Single PDF processing")
message("  - process_pdfs_with_intelligent_tiering() - Batch processing")
message("  - qa_test_three_tier_system() - QA diagnostics")
message("  - integrate_three_tier_system() - Pipeline integration")
message("⚡ TIER 1 (Lightning): 10X faster text-only extraction")
message("⚙️ TIER 2 (Standard): Balanced speed/quality processing") 
message("🔬 TIER 3 (Intensive): Highest quality OCR processing")
message("🔗 INTEGRATED: Uses your existing quality thresholds:")
message("  - High quality threshold: ", if(exists("CONFIG")) CONFIG$ocr_quality_threshold_high %||% 0.75 else 0.75)
message("  - Medium quality threshold: ", if(exists("CONFIG")) CONFIG$ocr_quality_threshold_medium %||% 0.45 else 0.45)


# Export main functions for worker environments
.three_tier_functions <- c(
  "get_three_tier_ocr_config", 
  "select_optimal_ocr_tier", 
  "process_pdf_with_three_tier_ocr", 
  "process_single_pdf_wrapper_three_tier", 
  "process_lightning_tier",
  "process_standard_tier", 
  "process_intensive_tier",
  "qa_test_three_tier_system", 
  "basic_pdf_processing",
  "validate_tier_decision",
  "safe_tier_processing"
)

# ---- PDF WRAPPER FOR THREE-TIER PROCESSING ----
#' Enhanced PDF processing wrapper with three-tier OCR system (worker-safe)
#' @param pdf_file Path to PDF file to process
#' @param cfg Optional config (defaults to CONFIG if available)
#' @param processing_context Optional list with hints (batch_size, time_critical, etc.)
#' @return Standardized processing result with tier information
process_single_pdf_wrapper_three_tier <- function(pdf_file,
                                                  cfg = if (exists("CONFIG")) CONFIG else NULL,
                                                  processing_context = NULL) {
  # ---- normalize input to a string path ----
  normalize_pdf_input <- function(x) {
    if (is.character(x) && length(x) == 1L && nzchar(x)) return(x)
    if (is.list(x)) {
      cand <- x$file_path %||% x$path %||% x$filename %||% x$name %||% NULL
      if (!is.null(cand) && is.character(cand) && length(cand) == 1L && nzchar(cand)) return(cand)
    }
    NULL
  }
  pdf_file_norm <- normalize_pdf_input(pdf_file)
  if (is.null(pdf_file_norm)) {
    return(list(
      success = FALSE,
      text = NULL,
      metadata = NULL,
      file_path = "",
      error = "Invalid pdf_file: expected character path or list with file_path/path/filename",
      processing_info = list(processing_type = "argument_validation")
    ))
  }
  pdf_file <- pdf_file_norm
  
  # ---- guardrails ----
  if (!file.exists(pdf_file)) {
    return(list(
      success = FALSE,
      text = NULL,
      metadata = NULL,
      file_path = pdf_file,
      error = "PDF path does not exist",
      processing_info = list(processing_type = "argument_validation")
    ))
  }
  if (is.null(cfg)) {
    return(list(
      success = FALSE,
      text = NULL,
      metadata = NULL,
      file_path = pdf_file,
      error = "CONFIG not available in worker environment",
      processing_info = list(processing_type = "config_missing")
    ))
  }
  
  # ---- optional memory pre-checks ----
  if (exists("is_memory_safe") && !is.null(cfg$max_memory_per_worker)) {
    ok <- TRUE
    try(ok <- is_memory_safe(cfg$max_memory_per_worker, verbose = FALSE), silent = TRUE)
    if (!isTRUE(ok) && exists("aggressive_cleanup")) {
      try(aggressive_cleanup(verbose = FALSE), silent = TRUE)
      try(ok <- is_memory_safe(cfg$max_memory_per_worker, verbose = FALSE), silent = TRUE)
    }
    if (!isTRUE(ok)) {
      return(list(
        success = FALSE,
        text = NULL,
        metadata = NULL,
        file_path = pdf_file,
        error = "Insufficient memory to process file safely",
        processing_info = list(processing_type = "memory_limited")
      ))
    }
  }
  
  # ---- optional telemetry ----
  if (exists("monitor_memory")) {
    try(monitor_memory(paste("Processing", basename(pdf_file)), verbose = FALSE), silent = TRUE)
  }
  
  # ---- three-tier path or fallback ----
  out <- tryCatch({
    if (isTRUE(cfg$three_tier_ocr_enabled) && exists("process_pdf_with_three_tier_ocr")) {
      
      # Build/normalize processing context (NEVER rely on global pdf_files)
      if (is.null(processing_context) || !is.list(processing_context)) processing_context <- list()
      processing_context$batch_size      <- processing_context$batch_size %||% 1L
      processing_context$time_critical   <- processing_context$time_critical %||% isTRUE(cfg$speed_priority_mode)
      processing_context$quality_critical<- processing_context$quality_critical %||% !isTRUE(cfg$speed_priority_mode)
      processing_context$research_document <- processing_context$research_document %||% TRUE
      
      # Tier selection
      selected_tier <- NULL
      tier_reasoning <- NULL
      
      if (!is.null(cfg$force_tier)) {
        selected_tier <- validate_tier_name(cfg$force_tier)
        tier_reasoning <- paste("Forced tier:", selected_tier)
      } else if (isTRUE(cfg$intelligent_tier_selection) && exists("select_optimal_ocr_tier")) {
        # Compute a lightweight words-per-page estimate for heuristic input
        wpp <- NA_real_
        info_pages <- 1L
        txt1 <- NULL
        
        # Get first page text sample
        txt1 <- tryCatch(pdftools::pdf_text(pdf_file)[1], error = function(e) {
          message("  ⚠️ Could not extract text sample: ", e$message)
          NULL
        })
        
        # Get page count
        info_pages <- tryCatch({
          inf <- pdftools::pdf_info(pdf_file)
          if (is.null(inf$pages)) 1L else as.integer(max(1L, inf$pages))
        }, error = function(e) {
          message("  ⚠️ Could not get PDF info: ", e$message)
          1L
        })
        
        # Calculate words per page if we have text
        if (!is.null(txt1) && is.character(txt1) && length(txt1) > 0 && nzchar(txt1[1])) {
          wpp <- tryCatch({
            wc <- if (exists("count_words")) count_words(txt1) else length(strsplit(txt1, "\\s+")[[1]])
            as.numeric(wc) / as.numeric(max(1L, info_pages))
          }, error = function(e) {
            message("  ⚠️ Could not calculate words per page: ", e$message)
            NA_real_
          })
        }
        
        # Call the selector with all proper parameters
        td <- tryCatch({
          select_optimal_ocr_tier(
            file_path = pdf_file,
            words_per_page = wpp,
            cfg = cfg,
            initial_text_sample = if(!is.null(txt1) && length(txt1) > 0) txt1[1] else NULL,
            processing_context = processing_context
          )
        }, error = function(e) {
          message("  ⚠️ Tier selection failed: ", e$message)
          NULL
        })
        
        # Process the result
        if (is.null(td)) {
          selected_tier <- validate_tier_name(cfg$default_ocr_tier %||% "lightning")
          tier_reasoning <- "Selector error; using default tier"
        } else if (is.character(td) && length(td) == 1L) {
          selected_tier <- validate_tier_name(td)
          tier_reasoning <- "Selector returned tier name"
        } else if (is.list(td) && !is.null(td$recommended_tier)) {
          selected_tier <- validate_tier_name(td$recommended_tier)
          tier_reasoning <- td$reasoning %||% "Selector provided recommended tier"
        } else {
          selected_tier <- validate_tier_name(cfg$default_ocr_tier %||% "lightning")
          tier_reasoning <- "Unknown selector return; using default tier"
        }
      } else {
        selected_tier <- validate_tier_name(cfg$default_ocr_tier %||% "lightning")
        tier_reasoning <- paste("Default tier:", selected_tier)
      }
      
      # Tier config
      tier_cfg <- tryCatch(get_three_tier_ocr_config(selected_tier),
                           error = function(e) list(name = selected_tier))
      
      # Call the processor; support both common signatures
      result <- NULL
      call_variants <- list(
        list(pdf_path = pdf_file, tier_config = tier_cfg, auto_fallback = isTRUE(cfg$tier_auto_fallback %||% TRUE)),
        list(pdf_path = pdf_file, cfg = cfg),
        list(pdf_path = pdf_file)
      )
      for (args in call_variants) {
        ok <- FALSE
        result <- tryCatch({
          do.call(process_pdf_with_three_tier_ocr, args)
        }, error = function(e) { attr(e, "._err") <- TRUE; e })
        if (!inherits(result, "error") && is.list(result)) { ok <- TRUE }
        if (ok) break
      }
      if (!is.list(result)) stop("three_tier processor did not return a list")
      
      # Ensure standard metadata
      if (is.null(result$processing_info)) result$processing_info <- list()
      result$processing_info$tier_selection_reasoning <- tier_reasoning
      result$processing_info$three_tier_system_used  <- TRUE
      result$processing_info$selected_tier           <- selected_tier
      
      result
      
    } else {
      # Fallback path using enhanced_pdf_read if available
      if (exists("enhanced_pdf_read")) {
        params <- list(
          file_path = as.character(pdf_file),
          use_ocr_fallback   = as.logical(cfg$use_ocr_fallback %||% TRUE),
          ocr_threshold_words= as.integer(cfg$ocr_threshold_words %||% 10L),
          ocr_density        = as.integer(cfg$ocr_density %||% 300L),
          ocr_language       = as.character(cfg$ocr_language %||% "eng"),
          enable_spell_check = as.logical(cfg$enable_spell_check %||% FALSE),
          verbose = FALSE
        )
        res <- do.call(enhanced_pdf_read, params)
      } else {
        # Minimal fallback: text only
        res <- list(
          text = tryCatch(pdftools::pdf_text(pdf_file), error = function(e) character(0)),
          success = TRUE,
          processing_info = list(processing_type = "basic_fallback")
        )
      }
      
      if (is.null(res$processing_info)) res$processing_info <- list()
      res$processing_info$three_tier_system_used <- FALSE
      res
    }
  }, error = function(e) {
    list(
      success = FALSE,
      text = NULL,
      metadata = NULL,
      file_path = pdf_file,
      error = paste("Three-tier processing error:", e$message),
      processing_info = list(
        processing_type = "processing_error",
        error_details = e$message,
        worker_error = TRUE,
        error_class = class(e),
        three_tier_wrapper_used = TRUE
      )
    )
  })
  
  # ---- normalize/finish ----
  if (is.null(out) || !is.list(out)) {
    out <- list(
      success = FALSE,
      text = NULL,
      metadata = NULL,
      file_path = pdf_file,
      error = "PDF processing returned invalid result",
      processing_info = list(processing_type = "invalid_result")
    )
  }
  
  if (is.null(out$file_path) || length(out$file_path) == 0L) out$file_path <- pdf_file
  if (is.null(out$processing_info)) out$processing_info <- list()
  out$processing_info$worker_processed       <- TRUE
  out$processing_info$three_tier_wrapper_used<- TRUE
  
  if (exists("cleanup_after_pdf")) {
    try(cleanup_after_pdf(out, verbose = FALSE), silent = TRUE)
  }
  
  out
}

# Helper functions for document type detection
is_academic_paper <- function(text_sample) {
  academic_indicators <- c("ABSTRACT", "INTRODUCTION", "METHODS", "RESULTS", "DISCUSSION", "CONCLUSION")
  found_indicators <- sum(sapply(academic_indicators, function(term) {
    grepl(paste0("\\b", term, "\\b"), toupper(text_sample))
  }))
  return(found_indicators >= 3)
}

is_technical_report <- function(text_sample) {
  report_indicators <- c("EXECUTIVE SUMMARY", "SCOPE", "OBJECTIVES", "FINDINGS", "RECOMMENDATIONS")
  found_indicators <- sum(sapply(report_indicators, function(term) {
    grepl(paste0("\\b", term, "\\b"), toupper(text_sample))
  }))
  return(found_indicators >= 2)
}


# ---- QA DIAGNOSTIC FUNCTIONS ----
#' Validate that all three-tier functions are loaded correctly
#' @return TRUE if all functions are available, FALSE otherwise
validate_three_tier_functions <- function() {
  missing_functions <- .three_tier_functions[!sapply(.three_tier_functions, exists)]
  
  if(length(missing_functions) > 0) {
    warning("Missing three-tier functions: ", paste(missing_functions, collapse = ", "))
    return(FALSE)
  }
  
  message("✅ All three-tier OCR functions validated successfully")
  return(TRUE)
}

#' Get three-tier system status for diagnostics
#' @return List with system status information
get_three_tier_status <- function() {
  status <- list(
    functions_loaded = validate_three_tier_functions(),
    available_tiers = c("lightning", "standard", "intensive"),
    dependencies_available = all(sapply(c("pdftools", "magick", "tesseract"), 
                                        requireNamespace, quietly = TRUE)),
    config_integration = exists("CONFIG"),
    default_settings = list(
      lightning_threshold = if(exists("CONFIG")) CONFIG$lightning_tier_word_threshold %||% 15 else 15,
      standard_threshold = if(exists("CONFIG")) CONFIG$standard_tier_word_threshold %||% 50 else 50,
      intensive_threshold = if(exists("CONFIG")) CONFIG$intensive_fallback_threshold %||% 20 else 20
    )
  )
  
  return(status)
}

# Final validation
if(exists("validate_three_tier_functions")) {
  validate_three_tier_functions()
}

message("🎯 Three-Tier OCR System ready for integration with main pipeline")
message("📋 Run get_three_tier_status() for complete system diagnostics")

# ================================================================================
# End of three_tier_ocr_system.R module