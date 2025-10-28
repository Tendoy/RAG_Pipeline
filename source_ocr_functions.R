# File Name: source_ocr_functions.R
# Author: John Bartos | Date: 2025-09-06
# Role: Tiered OCR engine that detects when pages need OCR, selects lightning/standard/intensive paths, quality-gates
#       preprocessing (basic/enhanced/noise_reduced), runs Tesseract, cleans text, and returns rich OCR diagnostics.

# Public API
#   load_ocr_dependencies(verbose=FALSE): Verifies availability of required OCR packages and returns TRUE/FALSE.
#   needs_ocr_processing(text_content, threshold_words=NULL, tier_context="standard"): Heuristically flags pages needing OCR and returns stats.
#   perform_ocr_with_multiple_approaches(pdf_path, text_content, config=NULL, tier_context="standard"):
#       Orchestrates need check, selects fast vs quality-based pipeline, and returns OCR result bundle.
#   process_page_with_ocr(page_image, config, page_number=NULL): Runs single-page OCR with preprocessing and thresholding.
#   validate_ocr_config(config): Applies defaults and bounds to an OCR config list and returns the validated config.
#   get_ocr_config_preset(use_case="balanced", custom_settings=NULL, tier_context="standard"): Builds a preset or custom OCR config.
#   get_ocr_processing_stats(ocr_result): Summarizes key metrics (time, pages, confidence, approaches) from an OCR result.
#   get_ocr_status(): Reports engine availability, capabilities, modes, and tier support.
#   qa_test_ocr_quality_assessment(pdf_path, test_pages=c(1,2), verbose=TRUE): Compares fast vs full quality assessment on sample pages.
#   qa_compare_ocr_approaches(pdf_path, test_page=1, verbose=TRUE): Benchmarks approach variants and recommends a path.

# Strategy & Control
#   assess_page_quality_for_ocr(page_image, pdf_path=NULL, page_num=NULL, skip_intensive_analysis=FALSE):
#       Scores density/contrast/sharpness/noise to pick basic/enhanced/noise_reduced with confidence.
#   perform_ocr_with_quality_selection(page_image, language="eng", force_approach=NULL, enable_fallbacks=TRUE,
#                                      skip_intensive_analysis=FALSE): Chooses approach (or honors force), evaluates fallbacks, returns best.

# OCR Backends & Runners
#   perform_ocr_processing_fast(pdf_path, original_text, pages_to_process, config): Speed-first OCR with capped density and minimal preprocessing.
#   perform_ocr_processing_quality_based(pdf_path, original_text, pages_to_process, config):
#       Pagewise quality assessment → adaptive preprocessing → OCR with per-page diagnostics.

# Helpers
#   preprocess_image_for_ocr(image, config): Enhances/normalizes/sharpens image; optional contrast boost.
#   clean_ocr_text(ocr_text, config): Trims artifacts, compacts whitespace, optionally runs simple spell-check.
#   perform_simple_spell_check(text): Fixes common OCR letter-shape confusions using lightweight rules.
#   get_ocr_confidence(ocr_result): Aggregates confidence heuristics from text length/words/engine into [0,1].
#   estimate_ocr_confidence(text): Estimates confidence (0–100) from alpha ratio and average word length.
#   `%||%`(x, y): Returns y when x is NULL, else x.
#   `%>%` (external): Pipe operator from magrittr used in preprocessing chains.

# Config Keys (consumed)
#   density (default 300; fast=150; bounded to 72–600); language ("eng"); enable_spell_check (FALSE/TRUE).
#   confidence_threshold (default 0.6, 0–1); enhance_contrast (FALSE/TRUE); ocr_quality_assessment (TRUE/FALSE).
#   ocr_force_approach ∈ {"basic","enhanced","noise_reduced",NULL}; ocr_fallback_enabled (TRUE/FALSE).
#   ocr_quality_threshold_high (default 0.75) ; ocr_quality_threshold_medium (default 0.45).
#   tier_context ∈ {"lightning","standard","intensive"}; ocr_threshold_words (optional per-page trigger).
#   CONFIG$ocr_quality_threshold_high/CONFIG$ocr_quality_threshold_medium (external) override assess_page_quality_for_ocr thresholds when present.

# Types
#   OCRCheckResult* = { needs_ocr*, page_stats*: { total_pages*, words_per_page*, avg_words_per_page*, pages_below_threshold*,
#                       pages_needing_ocr*, threshold_used*, tier_context* }, reason*, tier_context* }
#   QualityAssessmentResult* = { success*, quality_metrics*: { width*, height*, density*, density_score?, contrast_score?, sharpness_score?,
#                               noise_level?, noise_score?, composite_quality_score*, quality_tier*, recommended_approach*, confidence*,
#                               analysis_level* }, quality_tier*, recommended_approach*, confidence*, assessment_summary* }
#   OCRResult* = { text*: character[], ocr_pages*: integer[], ocr_stats*: OCRStats*, success*, tier_context* }
#   OCRStats* = { pages_processed*, successful_pages?, failed_pages?, confidence_scores?, processing_time*, processing_mode*,
#                 quality_assessments?, approach_usage? }
#   OCRConfig* = { density*, language*, enable_spell_check*, confidence_threshold*, enhance_contrast?, ocr_quality_assessment*,
#                  ocr_force_approach?, ocr_fallback_enabled*, ocr_quality_threshold_high*, ocr_quality_threshold_medium*,
#                  tier_context*, ocr_threshold_words? }
#   OCRStatus* = { available*, required_packages*, capabilities*, quality_based_ocr*, three_tier_integration*, qa_functions*, processing_modes*, tier_support* }

# Invariants / Contracts
#   • density is clamped to [72,600]; perform_ocr_processing_fast further caps effective density to ≤150.
#   • confidence_threshold and quality thresholds are clamped to [0,1].
#   • needs_ocr_processing uses tier defaults when threshold_words is NULL: lightning=15, standard=50, intensive=100.
#   • Fallback order for perform_ocr_with_quality_selection: basic→(enhanced,noise_reduced), enhanced→(noise_reduced,basic), noise_reduced→(enhanced,basic).

# Strategy Decision
#   perform_ocr_with_multiple_approaches: if !needs_ocr → return original text; else choose quality_based iff tier="intensive" OR
#   (tier="standard" AND ocr_quality_assessment) else fast; then run selected backend and attach tier_context.
#   assess_page_quality_for_ocr: composite = 0.3*density + 0.25*contrast + 0.25*sharpness + 0.2*noise; map to {high≥H, medium≥M, else poor} →
#   {basic, enhanced, noise_reduced} (H=0.75, M=0.45 or CONFIG overrides).

# Error Model
#   Missing deps -> load_ocr_dependencies returns FALSE (non-fatal); most OCR paths use tryCatch and return success=FALSE with error text;
#   QA helpers stop() on missing PDF file; otherwise functions prefer returning structured lists over throwing.

# Thread-safety
#   Functions are stateless per call (except read-only CONFIG and module-level OCR_AVAILABLE); safe for multi-process/page parallelism if
#   magick/tesseract engines are instantiated per worker.

# Deps
#   R packages: tesseract, magick, pdftools, stringr; optional: hunspell; utilities: magrittr (for %>%).

# Example
#   cfg <- get_ocr_config_preset("balanced"); chk <- needs_ocr_processing(text_pages); 
#   res <- perform_ocr_with_multiple_approaches("doc.pdf", text_pages, cfg, "standard"); stats <- get_ocr_processing_stats(res)

# Non-goals
#   Not a full PDF layout/segmentation system, language detector, or batch scheduler; does not manage file I/O beyond reading images.
# ================================================================================

# ---- DEPENDENCIES AND SETUP ----
load_ocr_dependencies <- function(verbose = FALSE) {
  required_packages <- c("tesseract", "magick", "pdftools")
  missing_packages <- character(0)
  
  for(pkg in required_packages) {
    if(!requireNamespace(pkg, quietly = TRUE)) {
      missing_packages <- c(missing_packages, pkg)
    }
  }
  
  if(length(missing_packages) > 0) {
    if(verbose) {
      message("OCR packages not available: ", paste(missing_packages, collapse = ", "))
      message("Install with: install.packages(c(", 
              paste0("\"", missing_packages, "\"", collapse = ", "), "))")
    }
    return(FALSE)
  }
  
  if(verbose) message("All OCR dependencies available")
  return(TRUE)
}

# ---- OCR DETECTION AND VALIDATION ----
needs_ocr_processing <- function(text_content, threshold_words = NULL, tier_context = "standard") {
  
  if(is.null(threshold_words)) {
    threshold_words <- switch(tier_context,
                              "lightning" = 15,
                              "standard" = 50,
                              "intensive" = 100,
                              50)
  }
  
  if(is.null(text_content) || length(text_content) == 0) {
    return(list(needs_ocr = TRUE, page_stats = list(), reason = "No text content",
                tier_context = tier_context))
  }
  
  page_word_counts <- sapply(text_content, function(page) {
    cleaned_text <- gsub("[^[:alnum:]\\s]", " ", page)
    words <- strsplit(trimws(cleaned_text), "\\s+")[[1]]
    length(words[nchar(words) > 0])
  })
  
  pages_needing_ocr <- which(page_word_counts < threshold_words)
  
  page_stats <- list(
    total_pages = length(text_content),
    words_per_page = page_word_counts,
    avg_words_per_page = round(mean(page_word_counts), 2),
    pages_below_threshold = length(pages_needing_ocr),
    pages_needing_ocr = pages_needing_ocr,
    threshold_used = threshold_words,
    tier_context = tier_context
  )
  
  needs_ocr <- length(pages_needing_ocr) > 0
  reason <- if(needs_ocr) {
    paste("Pages with insufficient text:", paste(pages_needing_ocr, collapse = ", "),
          "(threshold:", threshold_words, "words/page)")
  } else {
    paste("All pages have sufficient text (threshold:", threshold_words, "words/page)")
  }
  
  return(list(
    needs_ocr = needs_ocr,
    page_stats = page_stats,
    reason = reason,
    tier_context = tier_context
  ))
}

# ---- QUALITY-BASED OCR FUNCTIONS ----
assess_page_quality_for_ocr <- function(page_image, pdf_path = NULL, page_num = NULL, 
                                        skip_intensive_analysis = FALSE) {
  
  quality_metrics <- list()
  
  tryCatch({
    img_info <- magick::image_info(page_image)
    quality_metrics$width <- img_info$width
    quality_metrics$height <- img_info$height
    quality_metrics$density <- if(!is.null(img_info$density)) img_info$density else 150
    
    if(skip_intensive_analysis) {
      quality_metrics$density_score <- min(quality_metrics$density / 300, 1.0)
      
      if(quality_metrics$density_score >= 0.8) {
        quality_tier <- "high"
        recommended_approach <- "basic"
        confidence <- 0.7
      } else if(quality_metrics$density_score >= 0.5) {
        quality_tier <- "medium"
        recommended_approach <- "enhanced"
        confidence <- 0.6
      } else {
        quality_tier <- "poor"
        recommended_approach <- "noise_reduced"
        confidence <- 0.5
      }
      
      composite_score <- quality_metrics$density_score
      
    } else {
      tryCatch({
        histogram_info <- magick::image_histogram(page_image)
        quality_metrics$histogram_peaks <- length(histogram_info)
        quality_metrics$contrast_score <- min(length(histogram_info) / 50, 1.0)
      }, error = function(e) {
        quality_metrics$histogram_peaks <- 25
        quality_metrics$contrast_score <- 0.5
      })
      
      tryCatch({
        edges <- page_image %>%
          magick::image_convolve("Laplacian:0") %>%
          magick::image_histogram()
        quality_metrics$edge_strength <- length(edges)
        quality_metrics$sharpness_score <- min(length(edges) / 100, 1.0)
      }, error = function(e) {
        quality_metrics$edge_strength <- 50
        quality_metrics$sharpness_score <- 0.5
      })
      
      tryCatch({
        page_stats <- magick::image_statistics(page_image)
        if("overall" %in% names(page_stats) && "standard_deviation" %in% names(page_stats$overall)) {
          quality_metrics$noise_level <- page_stats$overall$standard_deviation
        } else {
          quality_metrics$noise_level <- 0.1
        }
        quality_metrics$noise_score <- 1 - min(quality_metrics$noise_level, 1.0)
      }, error = function(e) {
        quality_metrics$noise_level <- 0.1
        quality_metrics$noise_score <- 0.9
      })
      
      quality_metrics$density_score <- min(quality_metrics$density / 300, 1.0)
      
      quality_weights <- list(
        density = 0.3,
        contrast = 0.25,
        sharpness = 0.25,
        noise = 0.2
      )
      
      composite_score <- 
        quality_metrics$density_score * quality_weights$density +
        quality_metrics$contrast_score * quality_weights$contrast +
        quality_metrics$sharpness_score * quality_weights$sharpness +
        quality_metrics$noise_score * quality_weights$noise
      
      high_threshold <- if(exists("CONFIG") && !is.null(CONFIG$ocr_quality_threshold_high)) {
        CONFIG$ocr_quality_threshold_high
      } else {
        0.75
      }
      
      medium_threshold <- if(exists("CONFIG") && !is.null(CONFIG$ocr_quality_threshold_medium)) {
        CONFIG$ocr_quality_threshold_medium
      } else {
        0.45
      }
      
      if (composite_score >= high_threshold) {
        quality_tier <- "high"
        recommended_approach <- "basic"
        confidence <- 0.9
      } else if (composite_score >= medium_threshold) {
        quality_tier <- "medium" 
        recommended_approach <- "enhanced"
        confidence <- 0.7
      } else {
        quality_tier <- "poor"
        recommended_approach <- "noise_reduced"
        confidence <- 0.5
      }
    }
    
    quality_metrics$composite_quality_score <- round(composite_score, 3)
    quality_metrics$quality_tier <- quality_tier
    quality_metrics$recommended_approach <- recommended_approach
    quality_metrics$confidence <- confidence
    quality_metrics$analysis_level <- if(skip_intensive_analysis) "fast" else "full"
    
    return(list(
      success = TRUE,
      quality_metrics = quality_metrics,
      quality_tier = quality_tier,
      recommended_approach = recommended_approach,
      confidence = confidence,
      assessment_summary = paste0("Quality: ", quality_tier, " (", 
                                  round(composite_score, 2), ") -> ", 
                                  recommended_approach, " OCR",
                                  if(skip_intensive_analysis) " [fast analysis]" else "")
    ))
    
  }, error = function(e) {
    return(list(
      success = FALSE,
      quality_metrics = list(error = e$message),
      quality_tier = "medium",
      recommended_approach = "enhanced", 
      confidence = 0.5,
      assessment_summary = paste("Quality assessment failed ->", 
                                 "enhanced OCR (fallback)")
    ))
  })
}

# ---- THREE-TIER OPTIMIZED OCR PROCESSING ----
perform_ocr_with_multiple_approaches <- function(pdf_path, text_content, config = NULL, 
                                                 tier_context = "standard") {
  
  if(is.null(config)) {
    config <- switch(tier_context,
                     "lightning" = get_ocr_config_preset("fast"),
                     "standard" = get_ocr_config_preset("balanced"), 
                     "intensive" = get_ocr_config_preset("quality"),
                     get_ocr_config_preset("balanced"))
  }
  
  config$tier_context <- tier_context
  
  ocr_check <- needs_ocr_processing(text_content, 
                                    threshold_words = config$ocr_threshold_words,
                                    tier_context = tier_context)
  
  if(!ocr_check$needs_ocr) {
    return(list(
      text = text_content,
      ocr_pages = numeric(0),
      ocr_stats = ocr_check$page_stats,
      success = TRUE,
      tier_context = tier_context
    ))
  }
  
  if(!load_ocr_dependencies(verbose = FALSE)) {
    return(list(
      text = text_content,
      ocr_pages = numeric(0),
      ocr_stats = list(error = "OCR dependencies not available"),
      success = FALSE,
      tier_context = tier_context
    ))
  }
  
  use_quality_based_ocr <- switch(tier_context,
                                  "lightning" = FALSE,
                                  "standard" = config$ocr_quality_assessment %||% TRUE,
                                  "intensive" = TRUE,
                                  config$ocr_quality_assessment %||% TRUE)
  
  ocr_result <- tryCatch({
    if(use_quality_based_ocr) {
      perform_ocr_processing_quality_based(pdf_path, text_content, 
                                           ocr_check$page_stats$pages_needing_ocr, config)
    } else {
      perform_ocr_processing_fast(pdf_path, text_content, 
                                  ocr_check$page_stats$pages_needing_ocr, config)
    }
  }, error = function(e) {
    list(
      text = text_content,
      ocr_pages = numeric(0),
      ocr_stats = list(error = e$message),
      success = FALSE,
      tier_context = tier_context
    )
  })
  
  ocr_result$tier_context <- tier_context
  return(ocr_result)
}

# ---- FAST OCR PROCESSING FOR LIGHTNING TIER ----
perform_ocr_processing_fast <- function(pdf_path, original_text, pages_to_process, config) {
  
  density <- min(config$density %||% 150, 150)
  pdf_images <- magick::image_read_pdf(pdf_path, density = density)
  
  enhanced_text <- original_text
  ocr_stats <- list(
    pages_processed = length(pages_to_process),
    successful_pages = 0,
    failed_pages = 0,
    confidence_scores = list(),
    processing_time = 0,
    processing_mode = "fast"
  )
  
  start_time <- Sys.time()
  engine <- tesseract::tesseract(language = config$language %||% "eng")
  
  for(page_num in pages_to_process) {
    if(page_num <= length(pdf_images)) {
      
      page_result <- tryCatch({
        page_image <- pdf_images[page_num]
        
        processed_img <- page_image %>%
          magick::image_normalize()
        
        ocr_text <- tesseract::ocr(processed_img, engine = engine)
        
        word_count <- length(strsplit(trimws(ocr_text), "\\s+")[[1]])
        confidence <- estimate_ocr_confidence(ocr_text)
        
        if(word_count > 0) {
          cleaned_text <- ocr_text %>%
            gsub("\\s+", " ", .) %>%
            gsub("[{}\\[\\]<>]", "", .) %>%
            trimws()
          
          list(
            success = TRUE,
            text = cleaned_text,
            word_count = word_count,
            confidence = confidence
          )
        } else {
          list(success = FALSE, text = "", word_count = 0, confidence = 0)
        }
        
      }, error = function(e) {
        list(success = FALSE, text = "", word_count = 0, confidence = 0, error = e$message)
      })
      
      if(page_result$success) {
        enhanced_text[page_num] <- page_result$text
        ocr_stats$successful_pages <- ocr_stats$successful_pages + 1
        ocr_stats$confidence_scores[[as.character(page_num)]] <- page_result$confidence
      } else {
        ocr_stats$failed_pages <- ocr_stats$failed_pages + 1
      }
    }
  }
  
  ocr_stats$processing_time <- as.numeric(difftime(Sys.time(), start_time, units = "secs"))
  
  return(list(
    text = enhanced_text,
    ocr_pages = pages_to_process[1:ocr_stats$successful_pages],
    ocr_stats = ocr_stats,
    success = ocr_stats$successful_pages > 0
  ))
}

# ---- ENHANCED QUALITY-BASED OCR PROCESSING ----
perform_ocr_processing_quality_based <- function(pdf_path, original_text, pages_to_process, config) {
  
  pdf_images <- magick::image_read_pdf(pdf_path, density = config$density %||% 300)
  
  enhanced_text <- original_text
  ocr_stats <- list(
    pages_processed = length(pages_to_process),
    successful_pages = 0,
    failed_pages = 0,
    confidence_scores = list(),
    quality_assessments = list(),
    approach_usage = list(basic = 0, enhanced = 0, noise_reduced = 0),
    processing_time = 0,
    processing_mode = "quality_based"
  )
  
  start_time <- Sys.time()
  skip_intensive <- (config$tier_context == "lightning")
  
  for(page_num in pages_to_process) {
    if(page_num <= length(pdf_images)) {
      page_image <- pdf_images[page_num]
      
      page_result <- perform_ocr_with_quality_selection(
        page_image = page_image,
        language = config$language %||% "eng",
        force_approach = config$ocr_force_approach,
        enable_fallbacks = config$ocr_fallback_enabled %||% TRUE,
        skip_intensive_analysis = skip_intensive
      )
      
      if(page_result$success && page_result$word_count > 0) {
        cleaned_text <- clean_ocr_text(page_result$text, config)
        enhanced_text[page_num] <- cleaned_text
        
        ocr_stats$successful_pages <- ocr_stats$successful_pages + 1
        ocr_stats$confidence_scores[[as.character(page_num)]] <- page_result$confidence
        ocr_stats$quality_assessments[[as.character(page_num)]] <- page_result$quality_assessment
        
        approach_used <- page_result$approach_used
        if(approach_used %in% names(ocr_stats$approach_usage)) {
          ocr_stats$approach_usage[[approach_used]] <- ocr_stats$approach_usage[[approach_used]] + 1
        }
      } else {
        ocr_stats$failed_pages <- ocr_stats$failed_pages + 1
      }
    }
  }
  
  ocr_stats$processing_time <- as.numeric(difftime(Sys.time(), start_time, units = "secs"))
  
  return(list(
    text = enhanced_text,
    ocr_pages = pages_to_process[1:ocr_stats$successful_pages],
    ocr_stats = ocr_stats,
    success = ocr_stats$successful_pages > 0
  ))
}

# ---- ENHANCED OCR WITH QUALITY SELECTION ----
perform_ocr_with_quality_selection <- function(page_image, language = "eng", 
                                               force_approach = NULL,
                                               enable_fallbacks = TRUE,
                                               skip_intensive_analysis = FALSE) {
  
  if (is.null(force_approach)) {
    quality_assessment <- assess_page_quality_for_ocr(page_image, 
                                                      skip_intensive_analysis = skip_intensive_analysis)
    selected_approach <- quality_assessment$recommended_approach
    quality_info <- quality_assessment
  } else {
    selected_approach <- force_approach
    quality_info <- list(
      quality_tier = "unknown",
      assessment_summary = paste("Forced approach:", force_approach)
    )
  }
  
  preprocess_approaches <- list(
    basic = function(img) {
      img %>%
        magick::image_resize("150%") %>%
        magick::image_enhance() %>%
        magick::image_normalize()
    },
    enhanced = function(img) {
      img %>%
        magick::image_resize("200%") %>%
        magick::image_contrast(sharpen = 2) %>%
        magick::image_enhance() %>%
        magick::image_despeckle() %>%
        magick::image_normalize()
    },
    noise_reduced = function(img) {
      img %>%
        magick::image_resize("180%") %>%
        magick::image_despeckle() %>%
        magick::image_enhance() %>%
        magick::image_threshold(type = "white", threshold = "80%") %>%
        magick::image_normalize()
    }
  )
  
  engine <- tesseract::tesseract(language = language)
  
  primary_result <- tryCatch({
    processed_img <- preprocess_approaches[[selected_approach]](page_image)
    ocr_text <- tesseract::ocr(processed_img, engine = engine)
    word_count <- length(stringr::str_split(stringr::str_trim(ocr_text), "\\s+")[[1]])
    confidence <- estimate_ocr_confidence(ocr_text)
    
    list(
      text = ocr_text,
      success = TRUE,
      word_count = word_count,
      approach_used = selected_approach,
      confidence = confidence,
      is_primary = TRUE
    )
    
  }, error = function(e) {
    list(
      text = "",
      success = FALSE,
      word_count = 0,
      approach_used = selected_approach,
      confidence = 0,
      error = e$message,
      is_primary = TRUE
    )
  })
  
  if (enable_fallbacks && (!primary_result$success || primary_result$word_count < 5)) {
    
    fallback_order <- switch(selected_approach,
                             "basic" = c("enhanced", "noise_reduced"),
                             "enhanced" = c("noise_reduced", "basic"), 
                             "noise_reduced" = c("enhanced", "basic"),
                             c("enhanced", "basic"))
    
    best_result <- primary_result
    best_score <- primary_result$word_count * (primary_result$confidence / 100)
    
    for (fallback_approach in fallback_order) {
      fallback_result <- tryCatch({
        processed_img <- preprocess_approaches[[fallback_approach]](page_image)
        ocr_text <- tesseract::ocr(processed_img, engine = engine)
        word_count <- length(stringr::str_split(stringr::str_trim(ocr_text), "\\s+")[[1]])
        confidence <- estimate_ocr_confidence(ocr_text)
        score <- word_count * (confidence / 100)
        
        list(
          text = ocr_text,
          success = TRUE,
          word_count = word_count,
          approach_used = fallback_approach,
          confidence = confidence,
          score = score,
          is_primary = FALSE
        )
        
      }, error = function(e) {
        list(success = FALSE, score = 0, approach_used = fallback_approach, error = e$message)
      })
      
      if (fallback_result$success && fallback_result$score > best_score) {
        best_result <- fallback_result
        best_score <- fallback_result$score
      }
      
      if (best_result$word_count > 20 && best_result$confidence > 70) {
        break
      }
    }
    
    final_result <- best_result
  } else {
    final_result <- primary_result
  }
  
  final_result$quality_assessment <- quality_info
  final_result$selected_approach <- selected_approach
  
  return(final_result)
}

# ---- SINGLE PAGE OCR PROCESSING ----
process_page_with_ocr <- function(page_image, config, page_number = NULL) {
  
  tryCatch({
    engine <- tesseract::tesseract(language = config$language %||% "eng")
    processed_image <- preprocess_image_for_ocr(page_image, config)
    ocr_result <- tesseract::ocr(processed_image, engine = engine)
    
    confidence_data <- tryCatch({
      tesseract::ocr_data(processed_image, engine = engine)
    }, error = function(e) NULL)
    
    avg_confidence <- if(!is.null(confidence_data) && "confidence" %in% names(confidence_data)) {
      mean(confidence_data$confidence, na.rm = TRUE) / 100
    } else {
      0.8
    }
    
    cleaned_text <- clean_ocr_text(ocr_result, config)
    
    if(nchar(trimws(cleaned_text)) < 10 || avg_confidence < (config$confidence_threshold %||% 0.6)) {
      return(list(
        success = FALSE,
        text = "",
        confidence = avg_confidence,
        error = "OCR quality below threshold"
      ))
    }
    
    return(list(
      success = TRUE,
      text = cleaned_text,
      confidence = avg_confidence,
      word_count = length(strsplit(trimws(cleaned_text), "\\s+")[[1]])
    ))
    
  }, error = function(e) {
    return(list(
      success = FALSE,
      text = "",
      confidence = 0,
      error = e$message
    ))
  })
}

# ---- IMAGE PREPROCESSING ----
preprocess_image_for_ocr <- function(image, config) {
  tryCatch({
    processed <- image %>%
      magick::image_enhance() %>%
      magick::image_normalize() %>%
      magick::image_sharpen()
    
    if(!is.null(config$enhance_contrast) && config$enhance_contrast) {
      processed <- magick::image_contrast(processed, sharpen = 1)
    }
    
    return(processed)
  }, error = function(e) {
    return(image)
  })
}

# ---- OCR TEXT CLEANING ----
clean_ocr_text <- function(ocr_text, config) {
  if(is.null(ocr_text) || nchar(trimws(ocr_text)) == 0) {
    return("")
  }
  
  cleaned <- ocr_text %>%
    gsub("\\s+", " ", .) %>%
    gsub("[{}\\[\\]<>]", "", .) %>%
    gsub("\\n\\s*\\n", "\n\n", .) %>%
    trimws()
  
  enable_spell_check <- config$enable_spell_check %||% FALSE
  
  if(!is.null(config$tier_context)) {
    enable_spell_check <- switch(config$tier_context,
                                 "lightning" = FALSE,
                                 "standard" = enable_spell_check,
                                 "intensive" = TRUE,
                                 enable_spell_check)
  }
  
  if(enable_spell_check && requireNamespace("hunspell", quietly = TRUE)) {
    cleaned <- perform_simple_spell_check(cleaned)
  }
  
  return(cleaned)
}

# ---- SPELL CHECKING ----
perform_simple_spell_check <- function(text) {
  tryCatch({
    words <- strsplit(text, "\\s+")[[1]]
    
    corrections <- c(
      "tlie" = "the",
      "ilie" = "the", 
      "tiie" = "the",
      "rn" = "m",
      "ii" = "ll",
      "vv" = "w"
    )
    
    corrected_words <- sapply(words, function(word) {
      lower_word <- tolower(word)
      if(lower_word %in% names(corrections)) {
        if(word == toupper(word)) {
          return(toupper(corrections[[lower_word]]))
        } else if(substring(word, 1, 1) == toupper(substring(word, 1, 1))) {
          return(paste0(toupper(substring(corrections[[lower_word]], 1, 1)), 
                        substring(corrections[[lower_word]], 2)))
        } else {
          return(corrections[[lower_word]])
        }
      }
      return(word)
    })
    
    return(paste(corrected_words, collapse = " "))
  }, error = function(e) {
    return(text)
  })
}

# ---- OCR CONFIDENCE ASSESSMENT ----
get_ocr_confidence <- function(ocr_result) {
  if(is.null(ocr_result) || !ocr_result$success) {
    return(0)
  }
  
  confidence_factors <- list()
  
  text_length <- nchar(trimws(ocr_result$text))
  confidence_factors$length <- min(text_length / 100, 1.0)
  
  word_count <- ocr_result$word_count %||% 0
  confidence_factors$words <- min(word_count / 20, 1.0)
  
  confidence_factors$engine <- ocr_result$confidence %||% 0.5
  
  overall_confidence <- mean(unlist(confidence_factors))
  
  return(round(overall_confidence, 3))
}

estimate_ocr_confidence <- function(text) {
  if (nchar(stringr::str_trim(text)) == 0) return(0)
  
  total_chars <- nchar(text)
  alpha_chars <- nchar(gsub("[^A-Za-z]", "", text))
  word_boundaries <- length(stringr::str_extract_all(text, "\\b")[[1]])
  
  alpha_ratio <- alpha_chars / total_chars
  avg_word_length <- if (word_boundaries > 0) alpha_chars / (word_boundaries / 2) else 0
  
  confidence <- 50 + (alpha_ratio * 30) + 
    (min(avg_word_length / 5, 1) * 20)
  
  return(min(100, max(0, round(confidence))))
}

# ---- QA DIAGNOSTIC FUNCTIONS ----
qa_test_ocr_quality_assessment <- function(pdf_path, test_pages = c(1, 2), verbose = TRUE) {
  
  if(!file.exists(pdf_path)) {
    stop("Test PDF not found: ", pdf_path)
  }
  
  test_results <- list()
  
  for (page_num in test_pages) {
    tryCatch({
      page_image <- magick::image_read_pdf(pdf_path, pages = page_num, density = 300)
      page_image <- magick::image_convert(page_image, type = "Grayscale")
      
      quality_result_fast <- assess_page_quality_for_ocr(page_image, pdf_path, page_num, 
                                                         skip_intensive_analysis = TRUE)
      quality_result_full <- assess_page_quality_for_ocr(page_image, pdf_path, page_num, 
                                                         skip_intensive_analysis = FALSE)
      
      ocr_result <- perform_ocr_with_quality_selection(page_image)
      
      test_results[[paste0("page_", page_num)]] <- list(
        quality_assessment_fast = quality_result_fast,
        quality_assessment_full = quality_result_full,
        ocr_result = list(
          success = ocr_result$success,
          word_count = ocr_result$word_count,
          approach_used = ocr_result$approach_used,
          confidence = ocr_result$confidence
        )
      )
      
    }, error = function(e) {
      test_results[[paste0("page_", page_num)]] <- list(error = e$message)
    })
  }
  
  return(test_results)
}

qa_compare_ocr_approaches <- function(pdf_path, test_page = 1, verbose = TRUE) {
  
  if(!file.exists(pdf_path)) {
    stop("Test PDF not found: ", pdf_path)
  }
  
  tryCatch({
    page_image <- magick::image_read_pdf(pdf_path, pages = test_page, density = 300)
    page_image <- magick::image_convert(page_image, type = "Grayscale")
    
    quality_result <- perform_ocr_with_quality_selection(page_image, enable_fallbacks = TRUE)
    fast_result <- perform_ocr_with_quality_selection(page_image, enable_fallbacks = FALSE,
                                                      skip_intensive_analysis = TRUE)
    
    approaches <- c("basic", "enhanced", "noise_reduced")
    approach_results <- list()
    
    for(approach in approaches) {
      result <- perform_ocr_with_quality_selection(page_image, force_approach = approach, 
                                                   enable_fallbacks = FALSE)
      approach_results[[approach]] <- list(
        word_count = result$word_count,
        confidence = result$confidence,
        success = result$success
      )
    }
    
    comparison <- list(
      quality_based = list(
        approach_selected = quality_result$approach_used,
        word_count = quality_result$word_count,
        confidence = quality_result$confidence,
        quality_tier = quality_result$quality_assessment$quality_tier
      ),
      fast_approach = list(
        approach_selected = fast_result$approach_used,
        word_count = fast_result$word_count,
        confidence = fast_result$confidence,
        analysis_level = "fast"
      ),
      individual_approaches = approach_results,
      recommendation = if(quality_result$success) {
        paste("Quality-based OCR selected", quality_result$approach_used, 
              "approach and achieved", quality_result$word_count, "words")
      } else {
        "Quality-based OCR failed"
      }
    )
    
    return(comparison)
    
  }, error = function(e) {
    return(list(error = e$message))
  })
}

# ---- UTILITY FUNCTIONS ----
`%||%` <- function(x, y) if (is.null(x)) y else x

# ---- CONFIGURATION VALIDATION ----
validate_ocr_config <- function(config) {
  defaults <- list(
    density = 300,
    language = "eng",
    enable_spell_check = FALSE,
    parallel = FALSE,
    confidence_threshold = 0.6,
    enhance_contrast = FALSE,
    ocr_quality_assessment = TRUE,
    ocr_force_approach = NULL,
    ocr_fallback_enabled = TRUE,
    ocr_quality_threshold_high = 0.75,
    ocr_quality_threshold_medium = 0.45,
    tier_context = "standard"
  )
  
  validated_config <- modifyList(defaults, config)
  
  validated_config$density <- max(72, min(600, validated_config$density))
  validated_config$confidence_threshold <- max(0, min(1, validated_config$confidence_threshold))
  
  if(!is.null(validated_config$ocr_quality_threshold_high)) {
    validated_config$ocr_quality_threshold_high <- max(0, min(1, validated_config$ocr_quality_threshold_high))
  }
  
  if(!is.null(validated_config$ocr_quality_threshold_medium)) {
    validated_config$ocr_quality_threshold_medium <- max(0, min(1, validated_config$ocr_quality_threshold_medium))
  }
  
  if(!is.null(validated_config$ocr_force_approach)) {
    valid_approaches <- c("basic", "enhanced", "noise_reduced")
    if(!validated_config$ocr_force_approach %in% valid_approaches) {
      warning("Invalid ocr_force_approach: ", validated_config$ocr_force_approach, 
              ". Must be one of: ", paste(valid_approaches, collapse = ", "))
      validated_config$ocr_force_approach <- NULL
    }
  }
  
  if(!is.null(validated_config$tier_context)) {
    valid_tiers <- c("lightning", "standard", "intensive")
    if(!validated_config$tier_context %in% valid_tiers) {
      warning("Invalid tier_context: ", validated_config$tier_context,
              ". Must be one of: ", paste(valid_tiers, collapse = ", "))
      validated_config$tier_context <- "standard"
    }
  }
  
  return(validated_config)
}

get_ocr_processing_stats <- function(ocr_result) {
  
  if(is.null(ocr_result) || !is.list(ocr_result)) {
    return(list(error = "Invalid OCR result"))
  }
  
  stats <- list(
    success = ocr_result$success %||% FALSE,
    pages_processed = length(ocr_result$ocr_pages %||% numeric(0)),
    processing_time = ocr_result$ocr_stats$processing_time %||% 0,
    tier_context = ocr_result$tier_context %||% "unknown"
  )
  
  if(!is.null(ocr_result$ocr_stats$processing_mode)) {
    stats$processing_mode <- ocr_result$ocr_stats$processing_mode
  }
  
  if(!is.null(ocr_result$ocr_stats$approach_usage)) {
    stats$approach_usage = ocr_result$ocr_stats$approach_usage
    stats$total_approaches_used = sum(unlist(ocr_result$ocr_stats$approach_usage))
  }
  
  if(!is.null(ocr_result$ocr_stats$quality_assessments)) {
    quality_tiers <- sapply(ocr_result$ocr_stats$quality_assessments, function(qa) {
      qa$quality_tier %||% "unknown"
    })
    stats$quality_distribution = table(quality_tiers)
  }
  
  if(!is.null(ocr_result$ocr_stats$confidence_scores)) {
    stats$average_confidence = round(mean(unlist(ocr_result$ocr_stats$confidence_scores), na.rm = TRUE), 3)
  }
  
  return(stats)
}

get_ocr_config_preset <- function(use_case = "balanced", custom_settings = NULL, tier_context = "standard") {
  
  presets <- list(
    fast = list(
      density = 150,
      ocr_quality_assessment = FALSE,
      ocr_fallback_enabled = FALSE,
      confidence_threshold = 0.4,
      enable_spell_check = FALSE,
      tier_context = "lightning"
    ),
    balanced = list(
      density = 300,
      ocr_quality_assessment = TRUE,
      ocr_fallback_enabled = TRUE,
      confidence_threshold = 0.6,
      enable_spell_check = TRUE,
      tier_context = "standard"
    ),
    quality = list(
      density = 400,
      ocr_quality_assessment = TRUE,
      ocr_fallback_enabled = TRUE,
      confidence_threshold = 0.7,
      enhance_contrast = TRUE,
      enable_spell_check = TRUE,
      tier_context = "intensive"
    ),
    custom = list(
      tier_context = tier_context
    )
  )
  
  if(!use_case %in% names(presets)) {
    warning("Unknown use case: ", use_case, ". Using 'balanced' preset.")
    use_case <- "balanced"
  }
  
  config <- presets[[use_case]]
  
  if(!is.null(tier_context) && tier_context != "standard") {
    config$tier_context <- tier_context
  }
  
  if(!is.null(custom_settings)) {
    config <- modifyList(config, custom_settings)
  }
  
  return(validate_ocr_config(config))
}

# ---- MODULE INITIALIZATION ----
OCR_AVAILABLE <- load_ocr_dependencies(verbose = FALSE)

get_ocr_status <- function() {
  capabilities <- if(OCR_AVAILABLE) {
    c("image_conversion", "text_extraction", "confidence_scoring", 
      "quality_assessment", "adaptive_preprocessing", "three_tier_integration")
  } else {
    character(0)
  }
  
  return(list(
    available = OCR_AVAILABLE,
    required_packages = c("tesseract", "magick", "pdftools"),
    capabilities = capabilities,
    quality_based_ocr = OCR_AVAILABLE,
    three_tier_integration = TRUE,
    qa_functions = c("qa_test_ocr_quality_assessment", "qa_compare_ocr_approaches"),
    processing_modes = c("fast", "quality_based"),
    tier_support = c("lightning", "standard", "intensive")
  ))
}

.ocr_functions <- c(
  "perform_ocr_with_multiple_approaches", "needs_ocr_processing", 
  "validate_ocr_config", "get_ocr_status",
  "assess_page_quality_for_ocr", "perform_ocr_with_quality_selection",
  "perform_ocr_processing_quality_based",
  "perform_ocr_processing_fast",
  "qa_test_ocr_quality_assessment", "qa_compare_ocr_approaches", 
  "get_ocr_processing_stats",
  "get_ocr_config_preset", "estimate_ocr_confidence"
)

# ================================================================================
# End of source_ocr_functions.R module