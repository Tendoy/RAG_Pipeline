# File Name: document_processor.R
# Author: John Bartos | Date: 2025-09-06
# Role: Coordinate post-OCR PDF content into LLM-ready chunks using tier-aware strategies, logical/semantic sectioning,
#       enriched metadata, and deterministic summaries with robust fallbacks.

# Public API
# - process_documents(pdf_results): Orchestrates multi-document processing into chunks with aggregation and stats.
# - process_single_document(file_name, pdf_result, starting_chunk_id): Converts one PDF result to chunks and returns next id.
# - create_document_chunks(full_text, file_name, pdf_result): Chooses chunking path (academic/logical/simple/semantic) per tier.
# - create_simple_chunks_fallback(full_text, tier_info = NULL): Splits text by word bounds for a minimal, tier-aware fallback.
# - add_document_metadata(chunks, file_name, pdf_result, starting_chunk_id): Attaches document-level and quality metadata.
# - calculate_chunk_quality_metrics(content_text): Computes sentence/word/length density metrics and a quality score.
# - calculate_quality_score(metrics): Scores chunk quality from simple textual heuristics.
# - extract_tier_metadata_safe(pdf_result): Safely derives OCR tier and speed/quality flags from heterogeneous inputs.
# - extract_tier_metadata(...): Alias to extract_tier_metadata_safe for compatibility.
# - determine_processing_intensity(tier_info): Maps tier to execution knobs (fast/standard/enhanced).
# - adjust_thresholds_for_tier(tier_info, config): Produces min/max word thresholds with tier-specific reasoning.
# - get_processing_summary(all_chunks): Summarizes chunk totals/averages and tier usage/performance signals.
# - validate_document_processor(): Prints config/function checks for this module.

# Strategy & Control
# - process_documents(): Drives end-to-end flow (validate → per-doc process → accumulate → summarize).
# - create_document_chunks(): Selects academic vs logical vs semantic vs fallback chunking based on doc type, config, and tier.
# - determine_processing_intensity(): Encodes tier decisions used by downstream selection logic.

# Validation
# - validate_document_structure(pdf_result): Verifies text array and basic fields before processing.
# - validate_document_processor(): Emits config and function availability checks for operator debugging.

# Executors
# - create_simple_chunks_fallback(): Concrete chunk generator using word splitting with tier-aware sizes.

# Structure Builders
# - add_document_metadata(): Builds document/processing_config/quality annotations onto each chunk.
# - adjust_thresholds_for_tier(): Assembles {min_words,max_words,reasoning} used by chunkers.
# - calculate_chunk_quality_metrics(): Returns {sentences,words,characters,wps,avg_word_len,density,quality_score}.
# - calculate_quality_score(): Computes scalar quality_score ∈ (0,1] from metrics.
# - get_processing_summary(): Produces a ProcessingSummary including tier stats and performance gains.
# - calculate_tier_usage_statistics(all_chunks): Aggregates per-tier counts/percentages and fallback info.
# - calculate_performance_gains(all_chunks): Estimates average/max speed multipliers and time savings.
# - extract_tier_metadata_safe()/extract_tier_metadata(): Produce TierInfo used across strategies.

# Helpers
# - get_parallel_workers(cfg = CONFIG): Heuristically caps workers by cores/config for 32-core awareness.
# - should_use_parallel(cfg = CONFIG, n_items = 1): Advises parallelization based on config/work size.
# - initialize_config_defaults(): Ensures CONFIG exists and fills defaults idempotently.
# - classify_document_type(text): Labels text as academic_paper/technical_report/general_document via keywords.
# - safe_tier_count(tier_counts, tier_name): Safely returns a named tier count from a table.
# - `%||%`: Null-coalescing operator used for safe defaults.
# - detect_academic_sections (external): Academic section detector if present.
# - detect_enhanced_logical_sections (external): Logical section detector if present.
# - detect_fast_logical_sections (external): Lightweight section detector for lightning tier.
# - create_semantic_chunks (external): Semantic chunk builder over detected sections.
# - create_logical_chunks_engine (external): Logical chunk builder over sections.
# - intelligent_chunk_engine (external): General chunking engine used opportunistically.

# Config Keys (consumed)
# - parallel_max_workers, max_cores, parallel_processing.
# - min_paragraph_length (default 100), logical_chunking (FALSE), semantic_chunking (FALSE), max_chunk_words (4000).
# - section_min_words (50), section_max_words (400), enhanced_metadata (TRUE), semantic_threshold (0.7).

# Types
# - PdfResult = { success*, text*:[string], metadata?:{ title? }, processing_info?:{ selected_tier?|tier?|tier_used?,
#                 tier_selection_reasoning?, fallback_triggered?, three_tier_system_used?, estimated_speed_multiplier? },
#                 ocr_pages? }.
# - Chunk* = { title*, content*, sections?, word_count*, token_count?, keywords?, importance_score?, semantic_coherence?,
#              metadata?:{ section_type?, section_level?, original_section?, chunking_method?, tier_optimized?, tier_context?,
#                          document_position?, relative_importance?, quality_metrics? }, document_metadata?:{
#              source_file*, document_title*, total_pages*, processing_date*, chunk_id*, total_chunks_in_doc*,
#              processing_config*:{ logical_chunking*, semantic_chunking*, semantic_threshold*, word_range*, ocr_used*,
#                                   ocr_pages?, ocr_tier_used?, tier_reasoning?, fallback_triggered?, three_tier_system_used?,
#                                   estimated_speed_multiplier? } } }.
# - ProcessingStats (attr) = { documents_processed*, chunks_created*, total_words*, documents_skipped*, processing_errors* }.
# - TierInfo* = { tier*:"lightning"|"standard"|"intensive", speed_multiplier*, time_savings_percent*, quality_focused*,
#                 speed_focused*, fallback_used? }.
# - ProcessingContext* = { skip_advanced_analysis*, enable_enhanced_quality*, use_fast_chunking*, tier_context* }.
# - ProcessingSummary* = { total_chunks*, total_words*, avg_words_per_chunk*, processing_method*, documents_processed?,
#                          documents_skipped?, tier_usage_stats?, performance_optimization? }.
# - QualityMetrics* = { sentences*, words*, characters*, words_per_sentence*, avg_word_length*, text_density*, quality_score* }.
# - TierUsageStats = { tier_distribution*, lightning_percentage*, intensive_percentage*, standard_percentage*, fallback_count* }.
# - PerformanceOptimization = { avg_speed_multiplier*, max_speed_multiplier*, estimated_time_savings* }.

# Invariants / Contracts
# - initialize_config_defaults() is idempotent and guarantees required CONFIG keys before processing.
# - process_documents() stops on empty input and continues per-doc via tryCatch, always returning a list (may be empty).
# - extract_tier_metadata* returns a valid tier (defaults to "lightning") and consistent flags for strategy use.

# Strategy Decision
# - If academic_paper → detect_academic_sections; else if CONFIG$logical_chunking → logical detection; else → simple fallback.
# - Tier mapping: lightning → larger/faster; intensive → smaller/quality; standard → configured bounds.
# - If semantic_chunking and create_semantic_chunks exists → semantic chunks over sections; else prefer logical engine → else fallback.

# Error Model
# - Uses stop() for missing/invalid inputs; otherwise wraps per-doc/engine calls in tryCatch and degrades to simple fallback; logs via message().

# Thread-safety
# - Mutates global CONFIG via <<- and uses global state; functions are not reentrant/thread-safe without isolated CONFIG per worker.

# Deps
# - R packages: stringr, parallel.
# - Local calls via external helpers when available: detect_*_sections, create_*_chunks, intelligent_chunk_engine.

# Example
# - CONFIG <- initialize_config_defaults(); chunks <- process_documents(pdf_results)

# Non-goals
# - Does not perform OCR/PDF reading or file export; does not manage parallel clusters; avoids schema/file I/O beyond in-memory objects.
# ================================================================================

library(stringr)

#' NULL coalescing operator for safe parameter access
`%||%` <- function(a, b) if (!is.null(a)) a else b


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

#' Check if parallel processing should be used
#' @param cfg Configuration object
#' @param n_items Number of items to process
#' @return Logical indicating if parallel processing is recommended
should_use_parallel <- function(cfg = CONFIG, n_items = 1) {
  isTRUE(cfg$parallel_processing) && 
    get_parallel_workers(cfg) > 1L && 
    n_items > 1L
}

initialize_config_defaults <- function() {
  
  # Check if CONFIG exists, if not create it
  if (!exists("CONFIG", envir = .GlobalEnv)) {
    message("⚠️ CONFIG not found, creating with defaults...")
    CONFIG <<- list()
  }
  
  # Define default values
  default_config <- list(
    min_paragraph_length = 100,
    logical_chunking = FALSE,
    semantic_chunking = FALSE,
    max_chunk_words = 4000,
    section_min_words = 50,
    section_max_words = 400,
    enhanced_metadata = TRUE,
    semantic_threshold = 0.7
  )
  
  # Set any missing values to defaults
  for (param_name in names(default_config)) {
    if (is.null(CONFIG[[param_name]]) || length(CONFIG[[param_name]]) == 0) {
      CONFIG[[param_name]] <<- default_config[[param_name]]
      message("  🔧 Set ", param_name, " = ", default_config[[param_name]])
    }
  }
  
  message("✅ CONFIG validation completed")
  return(CONFIG)
}

# Call this function when the module loads
CONFIG <- initialize_config_defaults()

# ---- DOCUMENT PROCESSING COORDINATION ----
process_documents <- function(pdf_results) {
  message("🔄 Starting document processing coordination...")
  
  # Validate inputs
  if (is.null(pdf_results) || length(pdf_results) == 0) {
    stop("❌ No PDF results provided for processing")
  }
  
  # Extract successful reads with validation
  successful_reads <- pdf_results[sapply(pdf_results, function(x) x$success)]
  failed_reads <- pdf_results[sapply(pdf_results, function(x) !x$success)]
  
  # Report on processing status
  message("📊 Document processing status:")
  message("  ✅ Successful reads: ", length(successful_reads))
  message("  ❌ Failed reads: ", length(failed_reads))
  
  if (length(failed_reads) > 0) {
    message("  ⚠️ Failed documents:")
    for (fname in names(failed_reads)) {
      message("    - ", fname, ": ", failed_reads[[fname]]$error)
    }
  }
  
  if (length(successful_reads) == 0) {
    stop("❌ No successful PDF reads to process")
  }
  
  # Initialize processing tracking
  all_chunks <- list()
  chunk_counter <- 1
  processing_stats <- list(
    documents_processed = 0,
    chunks_created = 0,
    total_words = 0,
    documents_skipped = 0,
    processing_errors = list()
  )
  
  # Process each document
  for (fname in names(successful_reads)) {
    tryCatch({
      document_chunks <- process_single_document(fname, successful_reads[[fname]], chunk_counter)
      
      if (length(document_chunks$chunks) > 0) {
        all_chunks <- c(all_chunks, document_chunks$chunks)
        chunk_counter <- document_chunks$next_chunk_id
        processing_stats$documents_processed <- processing_stats$documents_processed + 1
        processing_stats$chunks_created <- processing_stats$chunks_created + length(document_chunks$chunks)
        processing_stats$total_words <- processing_stats$total_words + document_chunks$total_words
        
        message("    ✅ Added ", length(document_chunks$chunks), " chunks (", 
                document_chunks$total_words, " words)")
      } else {
        processing_stats$documents_skipped <- processing_stats$documents_skipped + 1
        message("    ⏭️ No chunks created (document too short or processing failed)")
      }
      
    }, error = function(e) {
      processing_stats$processing_errors[[fname]] <- e$message
      message("    ❌ Processing failed for ", fname, ": ", e$message)
    })
  }
  
  # Final processing summary
  message("\n📈 Document processing completed:")
  message("  📄 Documents processed: ", processing_stats$documents_processed)
  message("  📦 Total chunks created: ", processing_stats$chunks_created)
  message("  📝 Total words: ", processing_stats$total_words)
  message("  ⏭️ Documents skipped: ", processing_stats$documents_skipped)
  
  if (length(processing_stats$processing_errors) > 0) {
    message("  ❌ Processing errors: ", length(processing_stats$processing_errors))
  }
  
  if (length(all_chunks) == 0) {
    warning("⚠️ No chunks were created from any documents")
  }
  
  # Add processing metadata to results
  attr(all_chunks, "processing_stats") <- processing_stats
  
  return(all_chunks)
}

# ---- SINGLE DOCUMENT PROCESSING ----
process_single_document <- function(file_name, pdf_result, starting_chunk_id) {
  message("  🔄 Processing: ", file_name)
  
  # Ensure CONFIG is properly initialized
  if (!exists("CONFIG") || is.null(CONFIG)) {
    CONFIG <<- initialize_config_defaults()
  }
  
  # Validate pdf_result structure
  if (is.null(pdf_result$text) || length(pdf_result$text) == 0) {
    message("    ❌ PDF result contains no text array")
    return(list(chunks = list(), total_words = 0, next_chunk_id = starting_chunk_id))
  }
  
  # Combine all pages for this document with robust error handling
  tryCatch({
    full_text <- paste(pdf_result$text, collapse = "\n\n")
  }, error = function(e) {
    message("    ❌ Error combining text pages: ", e$message)
    return(list(chunks = list(), total_words = 0, next_chunk_id = starting_chunk_id))
  })
  
  tier_info <- extract_tier_metadata_safe(pdf_result)
  processing_context <- determine_processing_intensity(tier_info)
  
  # Document type classification and academic section detection
  doc_type <- classify_document_type(full_text)
  message("    📄 Document type: ", doc_type)
  
  if (doc_type == "academic_paper") {
    message("    🎓 Using academic section detection...")
    sections <- detect_academic_sections(full_text)
    message("    📋 Found ", length(sections), " academic sections")
    
    # Display academic section types found
    academic_types <- sapply(sections, function(s) s$academic_type %||% "other")
    academic_summary <- table(academic_types)
    message("    🏷️ Section types: ", paste(names(academic_summary), collapse = ", "))
  } else {
    # Use existing section detection for non-academic documents
    if (isTRUE(CONFIG$logical_chunking)) {
      sections <- detect_enhanced_logical_sections(full_text)
    } else {
      sections <- NULL
    }
  }
  
  # Validate document content with safe defaults
  full_text_trimmed <- trimws(full_text)  # Use base R trimws for reliability
  
  if (is.null(full_text_trimmed) || length(full_text_trimmed) == 0 || nchar(full_text_trimmed) == 0) {
    message("    ⚠️ Document contains no text after processing")
    return(list(chunks = list(), total_words = 0, next_chunk_id = starting_chunk_id))
  }
  
  # Skip if document is too short - with safe CONFIG access
  min_length <- ifelse(is.null(CONFIG$min_paragraph_length), 100, CONFIG$min_paragraph_length)
  
  if (nchar(full_text_trimmed) < min_length) {
    message("    ⏭️ Skipping (too short: ", nchar(full_text_trimmed), " chars, need ", min_length, ")")
    return(list(chunks = list(), total_words = 0, next_chunk_id = starting_chunk_id))
  }
  
  # Calculate document statistics
  total_words <- length(stringr::str_extract_all(full_text_trimmed, "\\b[A-Za-z]+\\b")[[1]])
  message("    📊 Document stats: ", nchar(full_text_trimmed), " chars, ", total_words, " words")
  
  # Apply processing based on configuration with safe defaults
  chunks <- create_document_chunks(full_text_trimmed, file_name, pdf_result)
  
  # Add document-level metadata to chunks
  if (length(chunks) > 0) {
    chunks <- add_document_metadata(chunks, file_name, pdf_result, starting_chunk_id)
  }
  
  return(list(
    chunks = chunks,
    total_words = total_words,
    next_chunk_id = starting_chunk_id + length(chunks)
  ))
}

# Document type classification
classify_document_type <- function(text) {
  # Simple heuristic: if text contains multiple academic section terms, classify as academic
  academic_indicators <- c("ABSTRACT", "INTRODUCTION", "METHODS", "RESULTS", "DISCUSSION", "CONCLUSION")
  
  found_indicators <- sum(sapply(academic_indicators, function(term) {
    str_detect(text, paste0("\\b", term, "\\b"))
  }))
  
  if (found_indicators >= 3) {
    return("academic_paper")
  } else if (str_detect(text, "EXECUTIVE SUMMARY|SCOPE|OBJECTIVES")) {
    return("technical_report")
  } else {
    return("general_document")
  }
}

# ---- DOCUMENT CHUNKING ORCHESTRATION ----
create_document_chunks <- function(full_text, file_name, pdf_result) {
  chunks <- list()
  
  # Extract tier information for processing decisions
  tier_info <- extract_tier_metadata_safe(pdf_result)
  processing_context <- determine_processing_intensity(tier_info)
  
  # Ensure CONFIG exists and has safe defaults
  logical_chunking <- ifelse(is.null(CONFIG$logical_chunking), FALSE, CONFIG$logical_chunking)
  semantic_chunking <- ifelse(is.null(CONFIG$semantic_chunking), FALSE, CONFIG$semantic_chunking)
  
  # Apply tier-aware chunking strategy
  adjusted_thresholds <- adjust_thresholds_for_tier(tier_info, CONFIG)
  min_words <- adjusted_thresholds$min_words
  max_words <- adjusted_thresholds$max_words
  
  tryCatch({
    # NEW: Document type classification and academic section detection
    doc_type <- classify_document_type(full_text)
    message("    📄 Document type: ", doc_type)
    
    sections <- NULL  # Initialize sections variable
    
    if (doc_type == "academic_paper") {
      message("    🎓 Using academic section detection...")
      sections <- detect_academic_sections(full_text)
      message("    📋 Found ", length(sections), " academic sections")
      
      # Display academic section types found
      academic_types <- sapply(sections, function(s) s$academic_type %||% "other")
      academic_summary <- table(academic_types)
      message("    🏷️ Section types: ", paste(names(academic_summary), collapse = ", "))
    } else if (logical_chunking) {  # FIXED: Missing CONFIG$ prefix
      message("    🎯 Detecting logical sections...")
      
      # Tier-aware section detection for non-academic documents
      if (processing_context$skip_advanced_analysis) {
        # Lightning tier: Fast section detection
        if (exists("detect_fast_logical_sections")) {
          sections <- detect_fast_logical_sections(full_text)
          message("    ⚡ Lightning mode: ", length(sections), " sections (fast detection)")
        } else {
          # Fallback to enhanced with speed hints
          sections <- detect_enhanced_logical_sections(full_text) 
          message("    ⚡ Lightning mode: ", length(sections), " sections (fallback)")
        }
      } else if (processing_context$enable_enhanced_quality) {
        # Intensive tier: Enhanced section detection
        if (exists("detect_enhanced_logical_sections")) {
          sections <- detect_enhanced_logical_sections(full_text)  
          message("    🔬 Intensive mode: ", length(sections), " sections (enhanced)")
        } else {
          sections <- detect_enhanced_logical_sections(full_text)  
          message("    🔬 Intensive mode: ", length(sections), " sections (standard)")
        }
      } else {
        # Standard tier: Normal detection  
        sections <- detect_enhanced_logical_sections(full_text)  
        message("    ⚙️ Standard mode: ", length(sections), " sections")
      }
    }  # FIXED: Moved closing brace to correct location
    
    # Display section summary if verbose mode and sections were detected
    if (!is.null(sections) && length(sections) > 0 && isTRUE(CONFIG$enhanced_metadata)) {
      message("    📋 Sections: ", paste(sapply(sections, function(s) s$title), collapse = ", "))
    }
    
    message("    🎯 ", adjusted_thresholds$reasoning)
    
    if (!is.null(sections) && length(sections) > 0) {
      # Use sections for chunking
      if (semantic_chunking && exists("create_semantic_chunks")) {
        message("    🧠 Creating semantic chunks...")
        
        threshold <- ifelse(is.null(CONFIG$semantic_threshold), 0.7, CONFIG$semantic_threshold)
        chunks <- create_semantic_chunks(sections, min_words, max_words, threshold)
        message("    ✅ Created ", length(chunks), " semantic chunks")
      } else if (exists("create_logical_chunks_engine")) {
        message("    📦 Creating logical chunks...")
        
        # FIXED: Pass full_text as first parameter and sections via dots
        chunks <- create_logical_chunks_engine(full_text, 
                                               min_words = min_words,  
                                               max_words = max_words, 
                                               sections = sections)   
        message("    ✅ Created ", length(chunks), " logical chunks")
      } else {
        message("    ⚠️ Chunking functions not available, falling back to simple chunking")
        chunks <- create_simple_chunks_fallback(full_text, tier_info)
      }
    } else {
      # Simple chunking fallback with tier awareness
      message("    📦 Using simple chunking...")
      chunks <- create_simple_chunks_fallback(full_text, tier_info)
    }
  }, error = function(e) {
    message("    ❌ Chunking failed, using simple fallback: ", e$message)
    chunks <- create_simple_chunks_fallback(full_text, tier_info)
  })
  
  return(chunks)
}

# ---- SIMPLE CHUNKING FALLBACK ----
create_simple_chunks_fallback <- function(full_text, tier_info = NULL) {
  # Don't pass ... or cfg to avoid parameter mismatch
  
  # Tier-aware bounds (ensure integers)
  base_max_words <- as.integer(CONFIG$max_chunk_words %||% 4000L)
  if (!is.null(tier_info)) {
    if (isTRUE(tier_info$speed_focused)) {
      max_words <- as.integer(round(base_max_words * 2.0))
      message("    ⚡ Lightning tier: Using larger chunks (", max_words, " words)")
    } else if (isTRUE(tier_info$quality_focused)) {
      max_words <- as.integer(round(base_max_words * 0.8))
      message("    🔬 Intensive tier: Using smaller chunks (", max_words, " words)")
    } else {
      max_words <- base_max_words
    }
  } else {
    max_words <- base_max_words
  }
  min_words <- as.integer(CONFIG$section_min_words %||% 200L)
  
  # Try the intelligent engine with MINIMAL parameters to avoid cfg issue
  if (exists("intelligent_chunk_engine")) {
    tryCatch({
      message("    🔧 Calling intelligent_chunk_engine...")
      chunks <- intelligent_chunk_engine(
        text = full_text,
        min_words = min_words,
        max_words = max_words,
        strategy = "simple"
        # DON'T pass cfg or ... to avoid parameter mismatch
      )
      
      if (is.list(chunks) && length(chunks) > 0) {
        tier_msg <- if (!is.null(tier_info)) paste0(" (", tier_info$tier, " tier optimized)") else ""
        message("    📦 Created ", length(chunks), " chunks via intelligent_chunk_engine", tier_msg)
        return(chunks)
      }
    }, error = function(e) {
      message("    ⚠️ intelligent_chunk_engine failed: ", e$message)
    })
  }
  
  # Pure basic splitting fallback
  message("    📦 Using basic word splitting fallback...")
  words <- strsplit(full_text, "\\s+")[[1]]
  simple_chunks <- character(0)
  
  for (i in seq(1, length(words), by = max_words)) {
    end_idx <- min(i + max_words - 1L, length(words))
    simple_chunks <- c(simple_chunks, paste(words[i:end_idx], collapse = " "))
  }
  
  # Convert to chunk objects
  chunks <- lapply(seq_along(simple_chunks), function(i) {
    wc <- as.integer(length(strsplit(simple_chunks[i], "\\s+")[[1]]))
    list(
      title = paste("Chunk", i),
      content = simple_chunks[i],
      sections = paste("Chunk", i),
      word_count = wc,
      token_count = wc,  # Simple approximation
      keywords = character(0),
      importance_score = 1.0,
      semantic_coherence = 1.0,
      metadata = list(
        section_type = "content",
        section_level = 1L,
        original_section = paste("Chunk", i),
        chunking_method = "basic_fallback",
        tier_optimized = !is.null(tier_info),
        tier_context = if (!is.null(tier_info)) tier_info$tier else "unknown"
      )
    )
  })
  
  tier_msg <- if (!is.null(tier_info)) paste0(" (", tier_info$tier, " tier optimized)") else ""
  message("    📦 Created ", length(chunks), " chunks via basic fallback", tier_msg)
  return(chunks)
}

# ---- DOCUMENT METADATA ENHANCEMENT ----
add_document_metadata <- function(chunks, file_name, pdf_result, starting_chunk_id) {
  
  if (!CONFIG$enhanced_metadata) {
    return(chunks)
  }
  
  message("    🏷️ Adding enhanced metadata...")
  
  # Calculate importance scores if available
  if (length(chunks) > 1 && !is.null(chunks[[1]]$importance_score)) {
    max_importance <- max(sapply(chunks, function(x) x$importance_score %||% 1.0))
  } else {
    max_importance <- 1.0
  }
  
  for (i in seq_along(chunks)) {
    # Add document-level metadata
    chunks[[i]]$document_metadata <- list(
      source_file = file_name,
      document_title = if (!is.null(pdf_result$metadata$title)) pdf_result$metadata$title else file_name,
      total_pages = length(pdf_result$text),
      processing_date = Sys.time(),
      chunk_id = starting_chunk_id + i - 1,
      total_chunks_in_doc = length(chunks),
      processing_config = list(
        logical_chunking = CONFIG$logical_chunking,
        semantic_chunking = CONFIG$semantic_chunking,
        semantic_threshold = CONFIG$semantic_threshold,
        word_range = paste(CONFIG$section_min_words, "-", CONFIG$section_max_words),
        ocr_used = !is.null(pdf_result$ocr_pages) && length(pdf_result$ocr_pages) > 0,
        ocr_pages = if (!is.null(pdf_result$ocr_pages)) pdf_result$ocr_pages else numeric(0),
        ocr_tier_used = pdf_result$processing_info$selected_tier %||% "unknown",
        tier_reasoning = pdf_result$processing_info$tier_selection_reasoning %||% "not_available",
        fallback_triggered = isTRUE(pdf_result$processing_info$fallback_triggered),
        three_tier_system_used = isTRUE(pdf_result$processing_info$three_tier_system_used),
        estimated_speed_multiplier = pdf_result$processing_info$estimated_speed_multiplier %||% 1.0
      )
    )
    
    # Add structural and quality metadata
    if (is.null(chunks[[i]]$metadata)) {
      chunks[[i]]$metadata <- list()
    }
    
    chunks[[i]]$metadata$document_position <- round(i / length(chunks), 3)
    
    if (max_importance > 0) {
      chunks[[i]]$metadata$relative_importance <- round(
        (chunks[[i]]$importance_score %||% 1.0) / max_importance, 3
      )
    }
    
    # Add readability and quality metrics
    content_text <- if (is.character(chunks[[i]]$content)) {
      paste(chunks[[i]]$content, collapse = " ")
    } else {
      chunks[[i]]$content
    }
    
    chunks[[i]]$metadata$quality_metrics <- calculate_chunk_quality_metrics(content_text)
    
    # Add affiliation metadata if detected
    if (!is.null(chunks[[1]]$document_metadata$affiliations)) {
      chunks[[i]]$document_metadata$affiliations <- chunks[[1]]$document_metadata$affiliations
    }
  }
  
  return(chunks)
}

# ---- CHUNK QUALITY METRICS ----
calculate_chunk_quality_metrics <- function(content_text) {
  tryCatch({
    # Basic text statistics
    sentences <- strsplit(content_text, "(?<=[.!?])\\s+", perl = TRUE)[[1]]
    words <- strsplit(str_trim(content_text), "\\s+")[[1]]
    
    # Calculate metrics
    metrics <- list(
      sentences = length(sentences),
      words = length(words),
      characters = nchar(content_text),
      words_per_sentence = if (length(sentences) > 0) round(length(words) / length(sentences), 2) else 0,
      avg_word_length = if (length(words) > 0) round(mean(nchar(words)), 2) else 0,
      text_density = round(length(words) / max(nchar(content_text), 1), 4)
    )
    
    # Quality indicators
    metrics$quality_score <- calculate_quality_score(metrics)
    
    return(metrics)
  }, error = function(e) {
    return(list(
      sentences = 0, words = 0, characters = 0,
      words_per_sentence = 0, avg_word_length = 0,
      text_density = 0, quality_score = 0,
      error = e$message
    ))
  })
}

# ---- QUALITY SCORING ----
calculate_quality_score <- function(metrics) {
  # Simple quality scoring based on text characteristics
  score <- 1.0
  
  # Penalize very short or very long sentences
  if (metrics$words_per_sentence > 0) {
    if (metrics$words_per_sentence < 5 || metrics$words_per_sentence > 50) {
      score <- score * 0.8
    }
  }
  
  # Penalize very short or very long words
  if (metrics$avg_word_length > 0) {
    if (metrics$avg_word_length < 3 || metrics$avg_word_length > 12) {
      score <- score * 0.9
    }
  }
  
  # Penalize very low text density (too much whitespace)
  if (metrics$text_density < 0.1) {
    score <- score * 0.7
  }
  
  return(round(score, 3))
}

# ---- THREE-TIER OCR INTEGRATION FUNCTIONS ----
extract_tier_metadata_safe <- function(pdf_result) {
  tier <- NULL
  
  # Try multiple locations in priority order
  tier_locations <- list(
    function() pdf_result$processing_info$selected_tier,
    function() pdf_result$processing_info$tier,
    function() {
      tier_name <- pdf_result$processing_info$tier_used
      if (grepl("Lightning", tier_name, ignore.case = TRUE)) return("lightning")
      if (grepl("Standard", tier_name, ignore.case = TRUE)) return("standard")
      if (grepl("Intensive", tier_name, ignore.case = TRUE)) return("intensive")
      return(NULL)
    }
  )
  for (extractor in tier_locations) {
    tier <- tryCatch(extractor(), error = function(e) NULL)
    if (!is.null(tier) && tier %in% c("lightning", "standard", "intensive")) {
      break
    }
  }
  
  # Fallback to lightning (most common in your pipeline)
  if (is.null(tier)) tier <- "lightning"
  
  # Calculate proper speed multiplier based on tier
  speed_multiplier <- switch(tier,
                             "lightning" = 10.0,    # 10X faster
                             "standard" = 1.0,      # Baseline speed
                             "intensive" = 0.1,     # 10X slower (0.1X speed)
                             1.0  # fallback
  )
  
  # Calculate time savings percentage
  time_savings_percent <- if (speed_multiplier > 1.0) {
    (speed_multiplier - 1.0) * 100  # Lightning: (10-1)*100 = 900%
  } else if (speed_multiplier < 1.0) {
    (speed_multiplier - 1.0) * 100  # Intensive: (0.1-1)*100 = -90%
  } else {
    0  # Standard: 0%
  }
  
  return(list(
    tier = tier,
    speed_multiplier = speed_multiplier,
    time_savings_percent = time_savings_percent,
    quality_focused = tier == "intensive",
    speed_focused = tier == "lightning",
    fallback_used = isTRUE(pdf_result$processing_info$fallback_triggered)
  ))
}

extract_tier_metadata <- extract_tier_metadata_safe

determine_processing_intensity <- function(tier_info) {
  list(
    skip_advanced_analysis = tier_info$speed_focused,
    enable_enhanced_quality = tier_info$quality_focused,
    use_fast_chunking = tier_info$speed_multiplier >= 5.0,
    tier_context = tier_info$tier
  )
}

adjust_thresholds_for_tier <- function(tier_info, config) {
  base_min <- config$section_min_words %||% 50
  base_max <- config$section_max_words %||% 400
  
  if (tier_info$speed_focused) {
    # Lightning: Larger chunks for speed
    list(
      min_words = as.integer(round(base_min * 1.5)),
      max_words = as.integer(round(base_max * 2.0)),
      reasoning = "Lightning tier: larger chunks for speed"
    )
  } else if (tier_info$quality_focused) {
    # Intensive: Smaller, more precise chunks
    list(
      min_words = as.integer(round(base_min * 0.7)),
      max_words = as.integer(round(base_max * 0.8)),
      reasoning = "Intensive tier: smaller chunks for precision"
    )
  } else {
    # Standard: Use configured values
    list(
      min_words = as.integer(base_min),
      max_words = as.integer(base_max),
      reasoning = "Standard tier: default thresholds"
    )
  }
}

# ---- UTILITY FUNCTIONS ----
# Null coalescing operator
`%||%` <- function(x, y) if (is.null(x)) y else x

# Document validation function
validate_document_structure <- function(pdf_result) {
  checks <- list(
    has_text = !is.null(pdf_result$text) && length(pdf_result$text) > 0,
    has_metadata = !is.null(pdf_result$metadata),
    text_not_empty = any(nchar(str_trim(pdf_result$text)) > 0)
  )
  
  return(all(unlist(checks)))
}

# ---- EXPORT PROCESSING SUMMARY ----
get_processing_summary <- function(all_chunks) {
  if (length(all_chunks) == 0) {
    return(list(
      total_chunks = 0,
      total_words = 0,
      avg_words_per_chunk = 0,
      processing_method = "none"
    ))
  }
  
  stats <- attr(all_chunks, "processing_stats")
  
  summary <- list(
    total_chunks = length(all_chunks),
    total_words = sum(sapply(all_chunks, function(x) x$word_count %||% 0)),
    avg_words_per_chunk = round(mean(sapply(all_chunks, function(x) x$word_count %||% 0)), 2),
    processing_method = if (CONFIG$semantic_chunking) "semantic" else if (CONFIG$logical_chunking) "logical" else "simple",
    documents_processed = if (!is.null(stats)) stats$documents_processed else "unknown",
    documents_skipped = if (!is.null(stats)) stats$documents_skipped else "unknown",
    # NEW: Three-tier statistics
    tier_usage_stats = calculate_tier_usage_statistics(all_chunks),
    performance_optimization = calculate_performance_gains(all_chunks)
  )
  
  return(summary)
}

safe_tier_count <- function(tier_counts, tier_name) {
  if (is.null(tier_counts) || length(tier_counts) == 0) {
    return(0L)
  }
  counts_list <- as.list(tier_counts)
  if (tier_name %in% names(counts_list)) {
    return(as.integer(counts_list[[tier_name]]))
  }
  return(0L)
}

calculate_tier_usage_statistics <- function(all_chunks) {
  if (length(all_chunks) == 0) return(NULL)
  
  tier_usage <- sapply(all_chunks, function(chunk) {
    # TRY MULTIPLE LOCATIONS for tier information
    tier <- NULL
    
    # Location 1: document_metadata$processing_config$ocr_tier_used
    if (!is.null(chunk$document_metadata$processing_config$ocr_tier_used)) {
      tier <- chunk$document_metadata$processing_config$ocr_tier_used
    }
    
    # Location 2: metadata$tier_context (from our chunking)
    if (is.null(tier) && !is.null(chunk$metadata$tier_context)) {
      tier <- chunk$metadata$tier_context
    }
    
    # Location 3: Check processing_info directly
    if (is.null(tier) && !is.null(chunk$processing_info$selected_tier)) {
      tier <- chunk$processing_info$selected_tier
    }
    
    # Default fallback
    return(tier %||% "unknown")
  })
  
  tier_usage <- tier_usage[!is.na(tier_usage)]  # Remove NAs first
  tier_counts <- table(tier_usage)
  
  # Initialize with explicit zeros (replace existing tier_list assignment)
  tier_list <- list(
    lightning = safe_tier_count(tier_counts, "lightning"),
    standard = safe_tier_count(tier_counts, "standard"),
    intensive = safe_tier_count(tier_counts, "intensive"),
    unknown = safe_tier_count(tier_counts, "unknown")
  )
  
  # Fill in actual counts
  for(tier_name in names(tier_counts)) {
    if(tier_name %in% names(tier_list)) {
      tier_list[[tier_name]] <- as.integer(tier_counts[[tier_name]])
    }
  }
  
  list(
    tier_distribution = tier_list,
    lightning_percentage = round(sum(tier_usage == "lightning") / length(tier_usage) * 100, 1),
    intensive_percentage = round(sum(tier_usage == "intensive") / length(tier_usage) * 100, 1),
    standard_percentage = round(sum(tier_usage == "standard") / length(tier_usage) * 100, 1),
    fallback_count = sum(sapply(all_chunks, function(chunk) {
      isTRUE(chunk$document_metadata$processing_config$fallback_triggered)
    })),
    debug_info = list(
      total_chunks = length(all_chunks),
      tier_sample = head(tier_usage, 3),
      found_locations = sum(!tier_usage %in% "unknown")
    )
  )
}

calculate_performance_gains <- function(all_chunks) {
  if (length(all_chunks) == 0) return(NULL)
  
  speed_multipliers <- sapply(all_chunks, function(chunk) {
    chunk$document_metadata$processing_config$estimated_speed_multiplier %||% 1.0
  })
  
  list(
    avg_speed_multiplier = round(mean(speed_multipliers), 2),
    max_speed_multiplier = max(speed_multipliers),
    estimated_time_savings = round((mean(speed_multipliers) - 1.0) * 100, 1)
  )
}

message("📄 document_processor.R loaded successfully")
message("🔧 Main function: process_documents()")
message("🔧 Helper functions: process_single_document(), add_document_metadata()")

#' Validate document processor configuration
validate_document_processor <- function() {
  cat("🔍 DOCUMENT PROCESSOR VALIDATION\n")
  cat("===============================\n")
  
  # Check CONFIG
  if (exists("CONFIG")) {
    cat("✅ CONFIG exists\n")
    
    required_params <- c("min_paragraph_length", "logical_chunking", "semantic_chunking", 
                         "max_chunk_words", "section_min_words", "section_max_words", "enhanced_metadata")
    
    for (param in required_params) {
      value <- CONFIG[[param]]
      if (is.null(value)) {
        cat("❌ ", param, ": NULL\n")
      } else {
        cat("✅ ", param, ": ", value, "\n")
      }
    }
  } else {
    cat("❌ CONFIG missing\n")
  }
  
  # Check required functions
  required_functions <- c("process_documents", "process_single_document", "create_document_chunks")
  
  cat("\nFunction availability:\n")
  for (func in required_functions) {
    if (exists(func)) {
      cat("✅ ", func, "\n")
    } else {
      cat("❌ ", func, "\n")
    }
  }
  
  cat("\n✅ Validation complete\n")
}

# ================================================================================
# End of document_processor.R module