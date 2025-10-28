# File Name: output_formatter.R
# Author: John Bartos | Date: 2025-09-06
# Role: LLM-optimized chunk formatting and export; builds JSON structures, summarizes document/chunk metadata and three-tier OCR
#       usage, performs intelligent file splitting and ZIP packaging, maintains compatibility with legacy orchestrators, and
#       emits diagnostics/statistics for downstream QA.
#
# Public API
# - export_results(all_chunks, CONFIG, pdf_results = NULL): Primary export entrypoint that delegates to an orchestrator when present or to export_results_legacy().
# - export_results_legacy(all_chunks, output_file, zip_filename = NULL, format_style = "llm_optimized"): Generates formatted output and optional ZIP using this module’s executors.
# - create_llm_optimized_json(all_chunks, output_file): Writes a rich JSON document (metadata, summaries, documents/chunks) for LLM workflows.
# - generate_comprehensive_output(all_chunks, successful_reads, processing_config, format_style = "llm_optimized"): Produces a single formatted text payload for all chunks.
# - format_chunk_for_llm(chunk, chunk_id, source_file, format_style = "llm_optimized"): Formats one chunk with headers/metrics/content for LLM consumption.
# - export_to_file(output_content, output_file, encoding = "UTF-8"): Writes text output to disk and reports success/failure.
# - create_individual_chunk_files(all_chunks, output_dir, format_style = "llm_optimized", create_zip = TRUE): Emits per-chunk files and optionally a ZIP archive.
# - create_word_based_file_splits(chunks, target_words_per_file, overlap_words = 500): Splits chunks into size-bounded parts with overlap for context retention.
# - generate_processing_statistics(all_chunks): Computes aggregate metrics (counts, ranges, semantic stats) across chunks.
# - display_processing_statistics(stats): Prints a human-readable summary from generate_processing_statistics().
#
# Strategy & Control
# - export_results(): Uses export_orchestrator_enhanced() if available; otherwise calls export_results_legacy() with CONFIG$output_file.
# - generate_comprehensive_output(): Chooses header/footer style by format_style and streams chunk formatting with progress logging.
# - create_individual_chunk_files(): Chooses ZIP vs loose files deterministically based on create_zip and creation success.
#
# Validation
# - validate_json_structure(json_data): Ensures required JSON top-level fields exist (metadata, documents) before write/consume.
#
# Executors
# - export_to_file(): Ensures directories, writes bytes, and verifies file creation.
# - create_llm_optimized_json(): Builds and writes canonical JSON; emits a minimal fallback on error.
# - export_results_legacy(): End-to-end text export + (optional) ZIP packaging with stats.
#
# Structure Builders
# - generate_comprehensive_output(): Assembles the full, ordered text output across all chunks.
# - create_llm_document_header(), create_standard_document_header(): Construct document-level headers for different styles.
# - create_document_footer(): Appends corpus-level statistics and timing to the output.
# - create_json_document_structure(all_chunks): Groups chunks by document and builds clean JSON entries.
# - create_processing_summary(all_chunks): Computes totals/averages and per-source counts for JSON.
# - create_three_tier_summary(all_chunks): Summarizes tier distribution and crude speed multipliers for JSON.
#
# Helpers
# - `%||%`(x, y): Null-coalescing default operator.
# - generate_chunk_summary(content, max_length = 200): Creates a brief chunk synopsis from leading sentences.
# - extract_key_topics(content): Returns up to five salient terms via simple frequency filtering.
# - get_chunk_count_by_source_safe(all_chunks): Safe per-source chunk counts with error fallback.
# - get_chunk_count_by_source(all_chunks): Fast per-source chunk counts (no error shielding).
# - clean_filename_for_json(filename) / clean_filename(filename): Produces human-readable titles from filenames.
# - generate_document_overview(doc_chunks): Builds a short document overview from the first chunk’s sentences.
# - extract_document_topics(doc_chunks): Extracts high-level topics across a document’s chunks.
# - generate_chunk_title_for_json(content) / generate_chunk_title(content): Derives a concise title from the first sentence.
# - clean_content_for_json(content) / clean_content(content): Sanitizes OCR artifacts and whitespace for serialization.
# - extract_document_processing_info(doc_chunks): Captures representative processing metadata for a document.
# - extract_chunk_tier(chunk): Resolves the tier from multiple metadata locations with normalization.
# - get_tier_speed_multiplier(tier): Maps tier → nominal speed multiplier.
# - validate_json_structure(json_data): Checks presence of required JSON sections.
# - create_llm_document_structure(all_chunks): Alternate JSON grouping builder (LLM-focused).
# - create_llm_optimized_header()/create_standard_header()/create_minimal_header(): Produce chunk headers by style.
# - format_chunk_content(chunk): Normalizes chunk body text into clean paragraphs.
# - create_llm_footer(chunk): Emits optional readability metrics block.
# - format_metadata_string(metadata) / format_document_metadata(doc_metadata): Flattens nested metadata into inline key=value strings.
# - extract_source_file(chunk): Selects a best-effort source filename from metadata.
# - validate_output_path(output_path, base_dir = getwd()): Guards against unsafe/escaped output paths.
# - create_overlap_chunks(previous_chunks, overlap_words): Builds an overlap preface for the next split.
# - create_split_file_content(chunks, part_number, total_parts, file_word_count, target_words): Renders a part file with tier stats and chunk bodies.
# - get_tier_stats_for_chunks(chunks) / get_chunk_tier_info(chunk): Summarize/resolve tier usage within a set.
# - format_chunk_for_llm_simple(...) / export_results_emergency(...): Minimal, resilient fallbacks for formatting/export.
# - export_orchestrator() (external), export_orchestrator_enhanced(...) (external), export_results_jsonl(...) (external): Optional orchestrators/extensions detected via exists().
#
# Config Keys (consumed)
# - output_file: Destination path for export_results() legacy path.
# - semantic_chunking, enhanced_metadata, semantic_threshold, section_min_words, section_max_words: Read from processing_config (or CONFIG) to shape headers/stats.
#
# Types
# - Chunk* = { content*, word_count*, title?, sections?, keywords?, metadata?, document_metadata?, importance_score?, semantic_coherence?, processing_info? }.
# - ProcessingConfig = { semantic_chunking?, enhanced_metadata?, semantic_threshold?, section_min_words?, section_max_words? }.
# - ProcessingStatistics* = { total_chunks*, total_words*, avg_words_per_chunk*, word_count_range*, median_words*, avg_importance?, importance_range?, avg_coherence?, coherence_range? }.
# - LlmJson* = { metadata*, processing_summary*, documents*, three_tier_ocr_summary? }.
# - DocumentEntry* = { title*, source_file*, chunk_count*, total_words*, overview?, main_topics?, processing_info?, chunks* }.
# - ChunkEntry* = { id*, title*, summary*, content*, word_count*, topics?, processing? }.
#
# Invariants / Contracts
# - export_results(): Deterministically selects orchestrator; falls back to export_results_legacy() if none present.
# - create_individual_chunk_files(): On successful ZIP creation, removes the temporary chunk directory; otherwise returns file list.
# - get_tier_speed_multiplier(): Returns one of {10.0, 1.0, 0.1} or 1.0 default; extract_chunk_tier() normalizes to {lightning|standard|intensive|unknown}.
#
# Strategy Decision
# - Prefer external orchestrator when exists(); else use legacy path with CONFIG$output_file.
# - Choose "llm_optimized" vs "standard/minimal" rendering based on format_style; include footer only for LLM-optimized.
# - File splitting appends overlap chunks until target_words_per_file is satisfied, preserving order.
#
# Error Model
# - Functions use tryCatch with message()/warning() logging; create_llm_optimized_json() writes a fallback JSON and returns FALSE on error.
# - export_results_legacy() stop()s on unrecoverable export failures; export_to_file() returns FALSE instead of throwing.
#
# Thread-safety
# - Pure R functions with filesystem writes; safe for single-process use per output path; no shared mutable state beyond module_load_time.
#
# Deps
# - R packages: stringr, utils (zip), jsonlite, tools.
# - Local/optional modules (when present): export_orchestrator/enhanced.
#
# Example
# - txt <- generate_comprehensive_output(all_chunks, list(), list(semantic_chunking = TRUE)); export_to_file(txt, "out/results.txt")
# - zip <- create_individual_chunk_files(all_chunks, "out", format_style = "llm_optimized", create_zip = TRUE)
# - ok <- create_llm_optimized_json(all_chunks, "out/results.json")
#
# Non-goals
# - Does not perform PDF reading/OCR/chunking; expects prebuilt chunks and metadata.
# - Not a database/streaming exporter; writes local files only (txt/json/zip).
# - No package installation or system configuration management.
# ================================================================================

# ---- QA DIAGNOSTIC: MODULE INITIALIZATION ----
if (!exists("module_load_time")) module_load_time <- list()
module_load_time$output_formatter <- Sys.time()
message("📄 Loading output_formatter.R module...")

# ---- DEPENDENCY VALIDATION ----
required_packages <- c("stringr", "utils")
missing_packages <- required_packages[!sapply(required_packages, function(x) {
  suppressWarnings(require(x, character.only = TRUE, quietly = TRUE))
})]

if(length(missing_packages) > 0) {
  stop("❌ QA FAIL: Missing required packages for output_formatter: ", 
       paste(missing_packages, collapse = ", "))
} else {
  message("✅ QA PASS: All required packages loaded for output_formatter")
}

# ---- COMPATIBILITY CHECK ----
# Note: export_results is defined later in this file, so we'll handle compatibility there
compatibility_mode <- exists("export_orchestrator")
if(compatibility_mode) {
  message("🔄 Export orchestrator detected - output_formatter operating in compatibility mode")
}

# Add this function to generate summaries
generate_chunk_summary <- function(content, max_length = 200) {
  # Extract first few sentences or key points
  sentences <- strsplit(content, "(?<=[.!?])\\s+", perl = TRUE)[[1]]
  
  summary <- ""
  for(sentence in sentences[1:min(3, length(sentences))]) {
    if(nchar(summary) + nchar(sentence) < max_length) {
      summary <- paste(summary, sentence)
    } else {
      break
    }
  }
  
  return(trimws(summary))
}

# Add topic extraction
extract_key_topics <- function(content) {
  # Simple keyword extraction
  words <- tolower(strsplit(content, "\\W+")[[1]])
  
  # Remove common words
  stopwords <- c("the", "and", "or", "but", "in", "on", "at", "to", "for", "of", "with", "by", "is", "are", "was", "were", "be", "been", "have", "has", "had", "do", "does", "did", "will", "would", "could", "should", "may", "might", "can", "this", "that", "these", "those")
  
  meaningful_words <- words[!words %in% stopwords & nchar(words) > 3]
  
  # Get top frequent terms
  word_freq <- table(meaningful_words)
  top_words <- names(sort(word_freq, decreasing = TRUE))[1:min(5, length(word_freq))]
  
  return(top_words)
}

if(exists("export_results_jsonl")) {
  message("📝 JSONL export capability detected")
}

create_llm_optimized_json <- function(all_chunks, output_file) {
  
  message("📄 Creating LLM-optimized JSON export...")
  
  tryCatch({
    
    # Validate inputs
    if(length(all_chunks) == 0) {
      message("⚠️ No chunks to export")
      writeLines('{"error": "No chunks available"}', output_file)
      return(FALSE)
    }
    
    # Create comprehensive JSON structure
    llm_json <- list(
      metadata = list(
        export_type = "Enhanced PDF Processing Results",
        total_chunks = length(all_chunks),
        total_documents = length(unique(sapply(all_chunks, function(x) {
          x$document_metadata$source_file %||% x$metadata$source_file %||% "unknown"
        }))),
        created = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
        purpose = "LLM processing and analysis",
        three_tier_system_enabled = TRUE,
        format_version = "2.0"
      ),
      
      # Calculate processing summary
      processing_summary = create_processing_summary(all_chunks),
      
      # Three-tier OCR summary
      three_tier_ocr_summary = create_three_tier_summary(all_chunks),
      
      # Document structure
      documents = create_json_document_structure(all_chunks)
    )
    
    # Write JSON to file
    json_content <- jsonlite::toJSON(llm_json, pretty = TRUE, auto_unbox = TRUE)
    writeLines(json_content, output_file)
    
    # Verify file creation
    if(file.exists(output_file)) {
      file_size <- round(file.size(output_file) / 1024, 1)
      message("✅ JSON export successful: ", basename(output_file))
      message("📊 File size: ", file_size, " KB")
      return(TRUE)
    } else {
      message("❌ JSON file creation failed")
      return(FALSE)
    }
    
  }, error = function(e) {
    message("❌ JSON export error: ", e$message)
    # Create minimal fallback JSON
    fallback_json <- list(
      error = "JSON export failed",
      message = e$message,
      total_chunks = length(all_chunks),
      created = format(Sys.time(), "%Y-%m-%d %H:%M:%S")
    )
    writeLines(jsonlite::toJSON(fallback_json, pretty = TRUE), output_file)
    return(FALSE)
  })
}

# ---- SUPPORTING FUNCTIONS FOR JSON STRUCTURE ----

create_processing_summary <- function(all_chunks) {
  # SAFE word count calculation - prevents the math error
  total_words <- 0
  
  for(i in seq_along(all_chunks)) {
    chunk <- all_chunks[[i]]
    
    # Safe extraction with validation
    wc <- chunk$word_count %||% chunk$metadata$word_count %||% 0
    
    # Ensure it's numeric
    if(is.character(wc)) {
      wc <- as.numeric(wc)
    }
    if(is.na(wc) || !is.numeric(wc)) {
      wc <- 0
    }
    
    total_words <- total_words + as.integer(wc)
  }
  
  avg_words <- if(length(all_chunks) > 0) round(total_words / length(all_chunks), 1) else 0
  
  list(
    total_words = as.integer(total_words),
    average_words_per_chunk = avg_words,
    processing_method = "Three-tier OCR system",
    chunk_count_by_source = get_chunk_count_by_source_safe(all_chunks)
  )
}

# Also add this safe helper function
get_chunk_count_by_source_safe <- function(all_chunks) {
  if(length(all_chunks) == 0) return(list())
  
  source_files <- sapply(all_chunks, function(x) {
    x$document_metadata$source_file %||% x$metadata$source_file %||% "unknown"
  })
  
  tryCatch({
    return(as.list(table(source_files)))
  }, error = function(e) {
    return(list("unknown" = length(all_chunks)))
  })
}

create_three_tier_summary <- function(all_chunks) {
  
  # Extract tier information from chunks
  tier_info <- sapply(all_chunks, function(chunk) {
    # Multiple ways to extract tier info
    tier <- chunk$document_metadata$processing_config$ocr_tier_used %||%
      chunk$metadata$tier_context %||%
      chunk$metadata$processing_tier %||%
      "unknown"
    
    # Clean up tier names
    if(grepl("lightning", tier, ignore.case = TRUE)) return("lightning")
    if(grepl("standard", tier, ignore.case = TRUE)) return("standard")
    if(grepl("intensive", tier, ignore.case = TRUE)) return("intensive")
    return("unknown")
  })
  
  # Count tier usage
  tier_counts <- table(tier_info)
  total_chunks <- length(all_chunks)
  
  # Calculate performance metrics
  lightning_count <- sum(tier_info == "lightning", na.rm = TRUE)
  standard_count <- sum(tier_info == "standard", na.rm = TRUE)
  intensive_count <- sum(tier_info == "intensive", na.rm = TRUE)
  
  # Estimate speed improvement
  speed_multiplier <- if(lightning_count > 0) {
    (lightning_count * 10 + standard_count * 1 + intensive_count * 0.1) / total_chunks
  } else {
    1.0
  }
  
  list(
    tier_distribution = as.list(tier_counts),
    performance_metrics = list(
      average_speed_multiplier = round(speed_multiplier, 1),
      lightning_percentage = round(lightning_count / total_chunks * 100, 1),
      estimated_time_savings_percent = round((speed_multiplier - 1) * 100, 0)
    ),
    tier_selection_summary = list(
      optimal_tier_usage = lightning_count + standard_count,
      fallback_usage = intensive_count,
      unknown_tier = sum(tier_info == "unknown", na.rm = TRUE)
    )
  )
}

create_json_document_structure <- function(all_chunks) {
  
  # Group chunks by document
  docs_by_file <- split(all_chunks, sapply(all_chunks, function(x) {
    x$document_metadata$source_file %||% x$metadata$source_file %||% "unknown.pdf"
  }))
  
  documents <- lapply(names(docs_by_file), function(filename) {
    doc_chunks <- docs_by_file[[filename]]
    
    list(
      title = clean_filename_for_json(filename),
      source_file = filename,
      chunk_count = length(doc_chunks),
      total_words = sum(sapply(doc_chunks, function(x) x$word_count %||% 0)),
      
      # Document-level summary
      overview = generate_document_overview(doc_chunks),
      main_topics = extract_document_topics(doc_chunks),
      
      # Processing information
      processing_info = extract_document_processing_info(doc_chunks),
      
      # Clean chunk structure
      chunks = lapply(seq_along(doc_chunks), function(i) {
        chunk <- doc_chunks[[i]]
        
        list(
          id = i,
          title = generate_chunk_title_for_json(chunk$content),
          summary = generate_chunk_summary(chunk$content %||% ""),
          content = clean_content_for_json(chunk$content),
          word_count = chunk$word_count %||% 0,
          topics = extract_key_topics(chunk$content %||% ""),
          
          # Processing metadata
          processing = list(
            ocr_tier = extract_chunk_tier(chunk),
            quality_score = chunk$metadata$quality_metrics$quality_score %||% 1.0,
            processing_timestamp = chunk$metadata$processing_timestamp %||% format(Sys.time(), "%Y-%m-%d %H:%M:%S")
          )
        )
      })
    )
  })
  
  return(documents)
}

# ---- UTILITY FUNCTIONS FOR JSON EXPORT ----

get_chunk_count_by_source <- function(all_chunks) {
  source_files <- sapply(all_chunks, function(x) {
    x$document_metadata$source_file %||% x$metadata$source_file %||% "unknown"
  })
  return(as.list(table(source_files)))
}

clean_filename_for_json <- function(filename) {
  # Convert filename to readable title
  title <- tools::file_path_sans_ext(basename(filename))
  title <- gsub("[-_]", " ", title)
  title <- tools::toTitleCase(title)
  return(title)
}

generate_document_overview <- function(doc_chunks) {
  if(length(doc_chunks) == 0) return("No content available")
  
  # Get first chunk content to create overview
  first_content <- doc_chunks[[1]]$content
  if(is.null(first_content)) return("No content available")
  
  # Create a brief overview from first few sentences
  sentences <- strsplit(first_content, "(?<=[.!?])\\s+", perl = TRUE)[[1]]
  overview_sentences <- sentences[1:min(2, length(sentences))]
  overview <- paste(overview_sentences, collapse = " ")
  
  # Limit length
  if(nchar(overview) > 200) {
    overview <- paste0(substr(overview, 1, 197), "...")
  }
  
  return(trimws(overview))
}

extract_document_topics <- function(doc_chunks) {
  if(length(doc_chunks) == 0) return(character(0))
  
  # Combine all content from document chunks
  all_content <- paste(sapply(doc_chunks, function(x) x$content %||% ""), collapse = " ")
  
  # Extract topics using the existing function
  return(extract_key_topics(all_content))
}

generate_chunk_title_for_json <- function(content) {
  if(is.null(content) || length(content) == 0) return("Untitled Chunk")
  
  # Get first sentence
  content_text <- if(is.character(content)) paste(content, collapse = " ") else as.character(content)
  sentences <- strsplit(content_text, "(?<=[.!?])\\s+", perl = TRUE)[[1]]
  
  if(length(sentences) == 0) return("Untitled Chunk")
  
  first_sentence <- sentences[1]
  if(nchar(first_sentence) > 80) {
    title <- paste0(substr(first_sentence, 1, 77), "...")
  } else {
    title <- first_sentence
  }
  
  return(trimws(title))
}

clean_content_for_json <- function(content) {
  if(is.null(content)) return("")
  
  # Convert to character if needed
  content_text <- if(is.character(content)) paste(content, collapse = "\n") else as.character(content)
  
  # Clean up common OCR artifacts
  cleaned <- content_text
  cleaned <- gsub("â€™", "'", cleaned, fixed = TRUE)
  cleaned <- gsub("â€œ", '"', cleaned, fixed = TRUE)
  cleaned <- gsub("â€", '"', cleaned, fixed = TRUE)
  cleaned <- gsub("â€‹", "", cleaned, fixed = TRUE)  # Zero-width spaces
  
  # Remove non-ASCII characters (optional - be careful with this)
  # cleaned <- gsub("[^\x01-\x7F]", "", cleaned)
  
  # Fix excessive whitespace
  cleaned <- gsub("\\s+", " ", cleaned)
  cleaned <- trimws(cleaned)
  
  return(cleaned)
}

extract_document_processing_info <- function(doc_chunks) {
  if(length(doc_chunks) == 0) return(list())
  
  # Get processing info from first chunk (representative)
  first_chunk <- doc_chunks[[1]]
  
  list(
    ocr_tier_used = extract_chunk_tier(first_chunk),
    processing_method = "Three-tier OCR system",
    fallback_triggered = !is.null(first_chunk$processing_info$fallback_triggered) && 
      first_chunk$processing_info$fallback_triggered,
    estimated_speed_multiplier = get_tier_speed_multiplier(extract_chunk_tier(first_chunk))
  )
}

extract_chunk_tier <- function(chunk) {
  # Multiple fallback locations for tier information
  tier <- chunk$document_metadata$processing_config$ocr_tier_used %||%
    chunk$metadata$tier_context %||%
    chunk$metadata$processing_tier %||%
    chunk$processing_info$selected_tier %||%
    "lightning"  # Default fallback
  
  # Clean up tier names
  if(grepl("lightning", tier, ignore.case = TRUE)) return("lightning")
  if(grepl("standard", tier, ignore.case = TRUE)) return("standard")
  if(grepl("intensive", tier, ignore.case = TRUE)) return("intensive")
  return("lightning")  # Default to lightning
}

get_tier_speed_multiplier <- function(tier) {
  switch(tier,
         "lightning" = 10.0,
         "standard" = 1.0,
         "intensive" = 0.1,
         1.0  # default
  )
}

# ---- ENHANCED ERROR HANDLING FOR JSON EXPORT ----

validate_json_structure <- function(json_data) {
  required_fields <- c("metadata", "documents")
  
  for(field in required_fields) {
    if(!field %in% names(json_data)) {
      warning("Missing required field in JSON structure: ", field)
      return(FALSE)
    }
  }
  
  return(TRUE)
}

create_llm_document_structure <- function(all_chunks) {
  # Group chunks by document
  docs_by_file <- split(all_chunks, sapply(all_chunks, function(x) x$document_metadata$source_file))
  
  documents <- lapply(names(docs_by_file), function(filename) {
    doc_chunks <- docs_by_file[[filename]]
    
    list(
      title = clean_filename(filename),
      source_file = filename,
      chunk_count = length(doc_chunks),
      total_words = sum(sapply(doc_chunks, function(x) x$word_count)),
      
      # Document-level summary
      overview = generate_document_overview(doc_chunks),
      main_topics = extract_document_topics(doc_chunks),
      
      # Clean chunk structure
      chunks = lapply(seq_along(doc_chunks), function(i) {
        chunk <- doc_chunks[[i]]
        
        list(
          id = i,
          title = generate_chunk_title(chunk$content),
          summary = generate_chunk_summary(chunk$content),
          content = clean_content(chunk$content),
          word_count = chunk$word_count,
          topics = extract_key_topics(chunk$content),
          
          # Minimal technical metadata
          processing = list(
            ocr_tier = chunk$document_metadata$processing_config$ocr_tier_used,
            quality_score = chunk$metadata$quality_metrics$quality_score %||% 1.0
          )
        )
      })
    )
  })
  
  return(documents)
}

clean_content <- function(content) {
  # Remove OCR artifacts and clean up text
  cleaned <- content
  
  # Remove common OCR errors (using simpler patterns)
  cleaned <- gsub("â€™", "'", cleaned, fixed = TRUE)
  cleaned <- gsub("â€œ", '"', cleaned, fixed = TRUE)
  cleaned <- gsub("â€", '"', cleaned, fixed = TRUE)
  cleaned <- gsub("â€‹", "", cleaned, fixed = TRUE)  # Zero-width spaces
  
  # Remove emoji-like artifacts (simpler pattern)
  cleaned <- gsub("[^\x01-\x7F]", "", cleaned)  # Remove non-ASCII characters
  
  # Fix spacing
  cleaned <- gsub("\\s+", " ", cleaned)
  cleaned <- trimws(cleaned)
  
  return(cleaned)
}

generate_chunk_title <- function(content) {
  # Extract a meaningful title from first sentence or header
  sentences <- strsplit(content, "(?<=[.!?])\\s+", perl = TRUE)[[1]]
  
  if(length(sentences) == 0 || is.na(sentences[1])) {
    return("Untitled Chunk")
  }
  
  first_sentence <- sentences[1]
  
  if(nchar(first_sentence) > 80) {
    title <- paste0(substr(first_sentence, 1, 77), "...")
  } else {
    title <- first_sentence
  }
  
  return(trimws(title))
}

clean_filename <- function(filename) {
  # Convert filename to readable title
  title <- tools::file_path_sans_ext(basename(filename))
  title <- gsub("[-_]", " ", title)
  title <- tools::toTitleCase(title)
  return(title)
}

generate_document_overview <- function(doc_chunks) {
  if(length(doc_chunks) == 0) return("No content available")
  
  # Get first chunk content to create overview
  first_content <- doc_chunks[[1]]$content
  if(is.null(first_content)) return("No content available")
  
  # Create a brief overview from first few sentences
  sentences <- strsplit(first_content, "(?<=[.!?])\\s+", perl = TRUE)[[1]]
  overview_sentences <- sentences[1:min(2, length(sentences))]
  overview <- paste(overview_sentences, collapse = " ")
  
  # Limit length
  if(nchar(overview) > 200) {
    overview <- paste0(substr(overview, 1, 197), "...")
  }
  
  return(trimws(overview))
}

extract_document_topics <- function(doc_chunks) {
  if(length(doc_chunks) == 0) return(character(0))
  
  # Combine all content from document chunks
  all_content <- paste(sapply(doc_chunks, function(x) x$content %||% ""), collapse = " ")
  
  # Extract topics using the existing function
  return(extract_key_topics(all_content))
}

# ---- LLM-OPTIMIZED CHUNK FORMATTING ----
#' Format a chunk for optimal LLM processing
#' 
#' @param chunk List containing chunk data with content, metadata, etc.
#' @param chunk_id Numeric ID for the chunk
#' @param source_file Character string of source file name
#' @param format_style Character - "llm_optimized", "standard", or "minimal"
#' @return Character string with formatted chunk content
format_chunk_for_llm <- function(chunk, chunk_id, source_file, format_style = "llm_optimized") {
  
  message("DEBUG: format_chunk_for_llm called with chunk_id=", chunk_id, ", format_style=", format_style)
  
  # ---- QA DIAGNOSTIC: INPUT VALIDATION ----
  if (is.null(chunk) || !is.list(chunk)) {
    warning("⚠️ QA WARNING: Invalid chunk object in format_chunk_for_llm")
    return("")
  }
  
  if (missing(chunk_id) || !is.numeric(chunk_id)) {
    warning("⚠️ QA WARNING: Invalid chunk_id in format_chunk_for_llm")
    chunk_id <- 1
  }
  
  if (missing(source_file)) {
    source_file <- "Unknown"
  }
  
  # Create header based on format style
  if (format_style == "llm_optimized") {
    header <- create_llm_optimized_header(chunk, chunk_id, source_file)
  } else if (format_style == "minimal") {
    header <- create_minimal_header(chunk, chunk_id, source_file)
  } else {
    header <- create_standard_header(chunk, chunk_id, source_file)
  }
  
  # Format content with clear structure
  content <- format_chunk_content(chunk)
  
  # Add footer if LLM optimized
  footer <- if (format_style == "llm_optimized") {
    create_llm_footer(chunk)
  } else {
    "\n"
  }
  
  return(paste0(header, content, footer))
}

# Emergency bypass for format_chunk_for_llm
format_chunk_for_llm_simple <- function(chunk, chunk_id, source_file, format_style = "llm_optimized") {
  
  # Simple, safe formatting without complex logic
  header <- paste0(
    "=== CHUNK ", chunk_id, " ===\n",
    "SOURCE: ", source_file, "\n",
    "TITLE: ", chunk$title %||% paste("Chunk", chunk_id), "\n",
    "WORD_COUNT: ", chunk$word_count %||% 0, "\n"
  )
  
  # Add sections if available
  if (!is.null(chunk$sections) && length(chunk$sections) > 0) {
    header <- paste0(header, "SECTIONS: ", paste(chunk$sections, collapse = " | "), "\n")
  }
  
  # Add keywords if available  
  if (!is.null(chunk$keywords) && length(chunk$keywords) > 0) {
    header <- paste0(header, "KEYWORDS: ", paste(chunk$keywords, collapse = ", "), "\n")
  }
  
  header <- paste0(header, "---\n")
  
  # Simple content formatting
  content <- if (is.null(chunk$content)) {
    "*No content available*\n"
  } else {
    if (is.character(chunk$content)) {
      paste(chunk$content, collapse = "\n")
    } else {
      as.character(chunk$content)
    }
  }
  
  return(paste0(header, content, "\n\n"))
}

# Emergency export function
export_results_emergency <- function(all_chunks, output_file, zip_filename = NULL) {
  
  message("💾 QA DIAGNOSTIC: Starting emergency results export...")
  
  tryCatch({
    if(length(all_chunks) == 0) {
      message("⚠️ No chunks to export")
      writeLines("# No content chunks were generated.", output_file)
      return(TRUE)
    }
    
    message("  📝 Generating simple output...")
    
    # Create simple header
    output_content <- paste0(
      "# ENHANCED PDF DOCUMENT CHUNKS\n",
      "# Generated: ", Sys.time(), "\n",
      "# Total Documents: 1\n",
      "# Total Chunks: ", length(all_chunks), "\n",
      "# Processing Mode: Semantic Chunking\n",
      "#", paste(rep("=", 80), collapse = ""), "\n\n"
    )
    
    # Add each chunk with simple formatting
    message("  📦 Formatting chunks (simple mode)...")
    for (i in seq_along(all_chunks)) {
      chunk <- all_chunks[[i]]
      source_file <- chunk$metadata$source_file %||% "Unknown"
      
      formatted_chunk <- format_chunk_for_llm_simple(chunk, i, source_file)
      output_content <- paste0(output_content, formatted_chunk)
    }
    
    # Export to file
    writeLines(output_content, output_file)
    
    if(file.exists(output_file)) {
      file_size <- file.size(output_file)
      message("  ✅ Successfully exported to: ", output_file)
      message("  📊 File size: ", format(file_size, units = "KB"))
      
      # Generate and display statistics
      total_words <- sum(sapply(all_chunks, function(x) x$word_count %||% 0))
      avg_words <- round(mean(sapply(all_chunks, function(x) x$word_count %||% 0)), 2)
      
      message("\n📊 PROCESSING STATISTICS:")
      message("  📦 Total chunks: ", length(all_chunks))
      message("  📝 Total words: ", format(total_words, big.mark = ","))
      message("  📊 Average words per chunk: ", avg_words)
      
      return(TRUE)
    } else {
      stop("Failed to create output file")
    }
    
  }, error = function(e) {
    message("❌ Emergency export failed: ", e$message)
    return(FALSE)
  })
}

# ---- HEADER CREATION FUNCTIONS ----
#' Create LLM-optimized header with comprehensive metadata
create_llm_optimized_header <- function(chunk, chunk_id, source_file) {
  header <- paste0(
    "=== CHUNK ", chunk_id, " ===\n",
    "SOURCE: ", source_file, "\n",
    "TITLE: ", chunk$title %||% paste("Chunk", chunk_id), "\n"
  )
  
  # Add sections information
  if (!is.null(chunk$sections) && length(chunk$sections) > 0) {
    header <- paste0(header, "SECTIONS: ", paste(chunk$sections, collapse = " | "), "\n")
  }
  
  # Add core metrics
  header <- paste0(
    header,
    "WORD_COUNT: ", chunk$word_count %||% 0, "\n"
  )
  
  # Add enhanced metrics if available
  if (!is.null(chunk$importance_score)) {
    header <- paste0(header, "IMPORTANCE: ", chunk$importance_score, "\n")
  }
  
  if (!is.null(chunk$semantic_coherence)) {
    header <- paste0(header, "COHERENCE: ", chunk$semantic_coherence, "\n")
  }
  
  # Add keywords
  if (!is.null(chunk$keywords) && length(chunk$keywords) > 0) {
    header <- paste0(header, "KEYWORDS: ", paste(chunk$keywords, collapse = ", "), "\n")
  }
  
  # Add metadata
  if (!is.null(chunk$metadata) && length(chunk$metadata) > 0) {
    metadata_str <- format_metadata_string(chunk$metadata)
    if (nchar(metadata_str) > 0) {
      header <- paste0(header, "METADATA: ", metadata_str, "\n")
    }
  }
  
  # Add document metadata if available
  if (!is.null(chunk$document_metadata)) {
    doc_meta_str <- format_document_metadata(chunk$document_metadata)
    if (nchar(doc_meta_str) > 0) {
      header <- paste0(header, "DOCUMENT: ", doc_meta_str, "\n")
    }
  }
  
  header <- paste0(header, "---\n")
  return(header)
}

#' Create standard header with basic information
create_standard_header <- function(chunk, chunk_id, source_file) {
  paste0(
    "## Chunk ", chunk_id, ": ", chunk$title %||% paste("Chunk", chunk_id), "\n",
    "**Source:** ", source_file, "\n",
    "**Sections:** ", paste(chunk$sections %||% "", collapse = ", "), "\n",
    "**Words:** ", chunk$word_count %||% 0, "\n\n"
  )
}

#' Create minimal header with just essential information
create_minimal_header <- function(chunk, chunk_id, source_file) {
  paste0(
    "# ", chunk$title %||% paste("Chunk", chunk_id), "\n",
    "*Words: ", chunk$word_count %||% 0, "*\n\n"
  )
}

# ---- CONTENT FORMATTING FUNCTIONS ----
#' Format chunk content for display
format_chunk_content <- function(chunk) {
  if (is.null(chunk$content)) {
    return("*No content available*\n")
  }
  
  content <- if (is.character(chunk$content)) {
    paste(chunk$content, collapse = "\n")
  } else {
    as.character(chunk$content)
  }
  
  # Clean up excessive whitespace
  content <- str_replace_all(content, "\\n{3,}", "\n\n")
  content <- str_trim(content)
  
  return(paste0(content, "\n"))
}

#' Create footer for LLM-optimized format
create_llm_footer <- function(chunk) {
  footer <- ""
  
  # Add readability metrics if available
  if (!is.null(chunk$metadata$readability)) {
    readability <- chunk$metadata$readability
    footer <- paste0(
      footer,
      "READABILITY: ",
      "sentences=", readability$sentences %||% "N/A", " | ",
      "words_per_sentence=", readability$words_per_sentence %||% "N/A", " | ",
      "avg_word_length=", readability$avg_word_length %||% "N/A", "\n"
    )
  }
  
  return(paste0(footer, "\n"))
}

# ---- METADATA FORMATTING HELPERS ----
#' Format metadata into a readable string
format_metadata_string <- function(metadata) {
  if (is.null(metadata) || length(metadata) == 0) return("")
  
  # Handle nested lists
  formatted_pairs <- c()
  for (name in names(metadata)) {
    value <- metadata[[name]]
    if (is.list(value)) {
      # Handle nested metadata
      nested_str <- paste(names(value), value, sep = "=", collapse = ";")
      formatted_pairs <- c(formatted_pairs, paste0(name, "={", nested_str, "}"))
    } else {
      formatted_pairs <- c(formatted_pairs, paste0(name, "=", value))
    }
  }
  
  return(paste(formatted_pairs, collapse = " | "))
}

#' Format document metadata into a readable string
format_document_metadata <- function(doc_metadata) {
  if (is.null(doc_metadata) || length(doc_metadata) == 0) return("")
  
  formatted_pairs <- c()
  for (name in names(doc_metadata)) {
    value <- doc_metadata[[name]]
    if (!is.null(value) && !is.na(value)) {
      # Format specific types
      if (name == "processing_date") {
        value <- format(value, "%Y-%m-%d %H:%M")
      } else if (name == "document_position") {
        value <- paste0(round(as.numeric(value) * 100, 1), "%")
      }
      formatted_pairs <- c(formatted_pairs, paste0(name, "=", value))
    }
  }
  
  return(paste(formatted_pairs, collapse = " | "))
}

# ---- COMPREHENSIVE OUTPUT GENERATION ----
#' Generate complete formatted output from all chunks
#' 
#' @param all_chunks List of all chunk objects
#' @param successful_reads List of successful PDF read results
#' @param processing_config List of processing configuration parameters
#' @param format_style Character - output format style
#' @return Character string with complete formatted output
generate_comprehensive_output <- function(all_chunks, successful_reads, processing_config, 
                                          format_style = "llm_optimized") {
  
  message("DEBUG: Starting generate_comprehensive_output with ", length(all_chunks), " chunks")
  
  # ---- QA DIAGNOSTIC: INPUT VALIDATION ----
  if (length(all_chunks) == 0) {
    warning("⚠️ QA WARNING: No chunks provided to generate_comprehensive_output")
    return("# No content available\n")
  }
  
  message("📝 Generating comprehensive output with ", length(all_chunks), " chunks...")
  
  # Create header based on format style
  if (format_style == "llm_optimized") {
    output_content <- create_llm_document_header(all_chunks, successful_reads, processing_config)
  } else {
    output_content <- create_standard_document_header(all_chunks, successful_reads, processing_config)
  }
  
  # Add each chunk with progress tracking
  message("  📦 Formatting chunks...")
  for (i in seq_along(all_chunks)) {
    message("DEBUG: Processing chunk ", i, " of ", length(all_chunks))
    if (i %% 10 == 0) {
      message("    📄 Processing chunk ", i, "/", length(all_chunks))
    }
    
    chunk <- all_chunks[[i]]
    source_file <- extract_source_file(chunk)
    
    message("DEBUG: About to call format_chunk_for_llm for chunk ", i)
    
    formatted_chunk <- format_chunk_for_llm(chunk, i, source_file, format_style)
    output_content <- paste0(output_content, formatted_chunk)
  }
  
  # Add footer summary
  if (format_style == "llm_optimized") {
    output_content <- paste0(output_content, create_document_footer(all_chunks, processing_config))
  }
  
  message("  ✅ Output generation complete")
  return(output_content)
}

# ---- DOCUMENT HEADER CREATION ----
#' Create LLM-optimized document header
create_llm_document_header <- function(all_chunks, successful_reads, processing_config) {
  semantic_chunking <- processing_config$semantic_chunking %||% FALSE
  enhanced_metadata <- processing_config$enhanced_metadata %||% FALSE
  semantic_threshold <- processing_config$semantic_threshold %||% 0.75
  section_min_words <- processing_config$section_min_words %||% 200
  section_max_words <- processing_config$section_max_words %||% 1500
  
  paste0(
    "# ENHANCED PDF DOCUMENT CHUNKS\n",
    "# Generated: ", Sys.time(), "\n",
    "# Total Documents: ", length(successful_reads), "\n",
    "# Total Chunks: ", length(all_chunks), "\n",
    "# Processing Mode: ", ifelse(isTRUE(semantic_chunking), "Semantic", "Logical"), " Chunking\n",
    "# Enhanced Metadata: ", isTRUE(enhanced_metadata), "\n",
    "# Semantic Threshold: ", semantic_threshold, "\n",
    "# Word Range: ", section_min_words, "-", section_max_words, " words\n",
    "#", paste(rep("=", 80), collapse = ""), "\n\n"
  )
}

#' Create standard document header
create_standard_document_header <- function(all_chunks, successful_reads, processing_config) {
  paste0(
    "# PDF Background Chunks\n",
    "# Generated: ", Sys.time(), "\n",
    "# Total chunks: ", length(all_chunks), "\n",
    "# Documents processed: ", length(successful_reads), "\n\n"
  )
}

# ---- DOCUMENT FOOTER CREATION ----
#' Create comprehensive document footer with statistics
create_document_footer <- function(all_chunks, processing_config) {
  semantic_chunking <- processing_config$semantic_chunking %||% FALSE
  
  footer <- paste0(
    "\n", paste(rep("=", 80), collapse = ""), "\n",
    "# PROCESSING SUMMARY\n",
    "# Total Chunks: ", length(all_chunks), "\n",
    "# Total Words: ", sum(sapply(all_chunks, function(x) x$word_count %||% 0)), "\n",
    "# Average Words per Chunk: ", round(mean(sapply(all_chunks, function(x) x$word_count %||% 0)), 2), "\n"
  )
  
  # Add semantic statistics if available
  if (semantic_chunking) {
    coherence_scores <- sapply(all_chunks, function(x) x$semantic_coherence %||% NA)
    importance_scores <- sapply(all_chunks, function(x) x$importance_score %||% NA)
    
    if (any(!is.na(coherence_scores))) {
      footer <- paste0(
        footer,
        "# Average Semantic Coherence: ", round(mean(coherence_scores, na.rm = TRUE), 3), "\n"
      )
    }
    
    if (any(!is.na(importance_scores))) {
      footer <- paste0(
        footer,
        "# Average Importance Score: ", round(mean(importance_scores, na.rm = TRUE), 3), "\n"
      )
    }
  }
  
  footer <- paste0(
    footer,
    "# Processing Completed: ", Sys.time(), "\n",
    paste(rep("=", 80), collapse = ""), "\n"
  )
  
  return(footer)
}

# ---- FILE EXPORT FUNCTIONS ----
#' Export chunks to file with comprehensive error handling
#' 
#' @param output_content Character string with formatted content
#' @param output_file Character string with output file path
#' @param encoding Character string specifying file encoding
#' @return Logical indicating success
export_to_file <- function(output_content, output_file, encoding = "UTF-8") {
  tryCatch({
    # Ensure output directory exists
    output_dir <- dirname(output_file)
    if (!dir.exists(output_dir)) {
      dir.create(output_dir, recursive = TRUE)
      message("  📁 Created output directory: ", output_dir)
    }
    
    # Write content to file
    writeLines(output_content, output_file, useBytes = TRUE)
    
    # Verify file was created successfully
    if (file.exists(output_file)) {
      file_size <- file.size(output_file)
      message("  ✅ Successfully exported to: ", output_file)
      message("  📊 File size: ", format(file_size, units = "KB"))
      return(TRUE)
    } else {
      warning("⚠️ QA WARNING: File was not created successfully")
      return(FALSE)
    }
    
  }, error = function(e) {
    message("❌ Error exporting file: ", e$message)
    return(FALSE)
  })
}

#' Create individual chunk files and ZIP archive
#' 
#' @param all_chunks List of all chunk objects
#' @param output_dir Character string with output directory path
#' @param format_style Character string specifying format style
#' @param create_zip Logical indicating whether to create ZIP file
#' @return Character vector of created file paths
create_individual_chunk_files <- function(all_chunks, output_dir, format_style = "llm_optimized", 
                                          create_zip = TRUE) {
  
  message("  📦 Creating individual chunk files...")
  
  # Create chunks subdirectory
  chunk_dir <- file.path(output_dir, "chunks")
  if (!dir.exists(chunk_dir)) {
    dir.create(chunk_dir, recursive = TRUE)
  }
  
  chunk_files <- c()
  
  # Create individual files with progress tracking
  for (i in seq_along(all_chunks)) {
    if (i %% 25 == 0) {
      message("    📄 Creating file ", i, "/", length(all_chunks))
    }
    
    chunk <- all_chunks[[i]]
    chunk_filename <- file.path(chunk_dir, sprintf("chunk_%03d.txt", i))
    
    # Format chunk content
    source_file <- extract_source_file(chunk)
    chunk_content <- format_chunk_for_llm(chunk, i, source_file, format_style)
    
    # Write individual file
    tryCatch({
      writeLines(chunk_content, chunk_filename, useBytes = TRUE)
      chunk_files <- c(chunk_files, chunk_filename)
    }, error = function(e) {
      warning("⚠️ Failed to create chunk file ", i, ": ", e$message)
    })
  }
  
  message("  ✅ Created ", length(chunk_files), " individual chunk files")
  
  # Create ZIP file if requested
  if (create_zip && length(chunk_files) > 0) {
    zip_file <- file.path(output_dir, "pdf_chunks.zip")
    
    tryCatch({
      # Change to chunk directory for relative paths in ZIP
      old_wd <- getwd()
      setwd(chunk_dir)
      
      # Create ZIP with relative paths
      zip_result <- zip("../pdf_chunks.zip", list.files(".", pattern = "*.txt"), 
                        flags = "-r9X", extras = "-q")
      
      setwd(old_wd)
      
      if (zip_result == 0 && file.exists(zip_file)) {
        zip_size <- file.size(zip_file)
        message("  📦 Created ZIP file: ", zip_file)
        message("  📊 ZIP size: ", format(zip_size, units = "KB"))
        
        # Clean up individual files after successful ZIP creation
        unlink(chunk_dir, recursive = TRUE)
        message("  🗑️ Cleaned up individual chunk files")
        
        return(zip_file)
      } else {
        warning("⚠️ ZIP creation failed")
        return(chunk_files)
      }
      
    }, error = function(e) {
      setwd(old_wd)
      warning("⚠️ Error creating ZIP file: ", e$message)
      return(chunk_files)
    })
  } else {
    return(chunk_files)
  }
}

# ---- UTILITY FUNCTIONS ----
#' Null coalescing operator
`%||%` <- function(x, y) if (is.null(x)) y else x

#' Extract source file from chunk metadata
extract_source_file <- function(chunk) {
  if (!is.null(chunk$document_metadata$source_file)) {
    return(chunk$document_metadata$source_file)
  } else if (!is.null(chunk$metadata$source_file)) {
    return(chunk$metadata$source_file)
  } else {
    return("Unknown")
  }
}

validate_output_path <- function(output_path, base_dir = getwd()) {
  # Normalize paths
  output_path <- normalizePath(output_path, mustWork = FALSE)
  base_dir <- normalizePath(base_dir, mustWork = TRUE)
  
  # Check if output is within allowed directory
  if (!startsWith(output_path, base_dir)) {
    stop("Output path outside allowed directory: ", output_path)
  }
  
  # Check for suspicious patterns
  suspicious_patterns <- c("\\.\\.", "~", "/etc/", "/var/", "C:\\Windows", "C:\\System")
  for (pattern in suspicious_patterns) {
    if (grepl(pattern, output_path, fixed = TRUE)) {
      stop("Suspicious path pattern detected: ", pattern)
    }
  }
  
  return(TRUE)
}

#' Generate processing statistics for chunks
#' 
#' @param all_chunks List of all chunk objects
#' @return List with comprehensive statistics
generate_processing_statistics <- function(all_chunks) {
  if (length(all_chunks) == 0) {
    return(list(
      total_chunks = 0,
      total_words = 0,
      avg_words_per_chunk = 0,
      word_count_range = c(0, 0)
    ))
  }
  
  word_counts <- sapply(all_chunks, function(x) x$word_count %||% 0)
  importance_scores <- sapply(all_chunks, function(x) x$importance_score %||% NA)
  coherence_scores <- sapply(all_chunks, function(x) x$semantic_coherence %||% NA)
  
  stats <- list(
    total_chunks = length(all_chunks),
    total_words = sum(word_counts),
    avg_words_per_chunk = round(mean(word_counts), 2),
    word_count_range = c(min(word_counts), max(word_counts)),
    median_words = median(word_counts)
  )
  
  # Add semantic statistics if available
  if (any(!is.na(importance_scores))) {
    stats$avg_importance = round(mean(importance_scores, na.rm = TRUE), 3)
    stats$importance_range = c(min(importance_scores, na.rm = TRUE), 
                               max(importance_scores, na.rm = TRUE))
  }
  
  if (any(!is.na(coherence_scores))) {
    stats$avg_coherence = round(mean(coherence_scores, na.rm = TRUE), 3)
    stats$coherence_range = c(min(coherence_scores, na.rm = TRUE), 
                              max(coherence_scores, na.rm = TRUE))
  }
  
  return(stats)
}

#' Display processing statistics in a formatted way
display_processing_statistics <- function(stats) {
  message("\n📊 FINAL PROCESSING STATISTICS:")
  message("  📦 Total chunks: ", stats$total_chunks)
  message("  📝 Total words: ", format(stats$total_words, big.mark = ","))
  message("  📊 Average words per chunk: ", stats$avg_words_per_chunk)
  message("  📏 Word count range: ", stats$word_count_range[1], "-", stats$word_count_range[2])
  message("  📈 Median words per chunk: ", stats$median_words)
  
  if (!is.null(stats$avg_importance)) {
    message("  ⭐ Average importance: ", stats$avg_importance)
    message("  🎯 Importance range: ", stats$importance_range[1], "-", stats$importance_range[2])
  }
  
  if (!is.null(stats$avg_coherence)) {
    message("  🧠 Average coherence: ", stats$avg_coherence)
    message("  🔗 Coherence range: ", stats$coherence_range[1], "-", stats$coherence_range[2])
  }
}


# ---- INTELLIGENT FILE SPLITTING FOR LLM OPTIMIZATION ----

create_word_based_file_splits <- function(chunks, target_words_per_file, overlap_words = 500) {
  if(length(chunks) == 0) return(list())
  
  splits <- list()
  current_split <- list()
  current_word_count <- 0
  
  for(i in seq_along(chunks)) {
    chunk <- chunks[[i]]
    chunk_words <- chunk$word_count %||% length(strsplit(chunk$content, "\\s+")[[1]])
    
    # Check if adding this chunk would exceed target
    if(current_word_count + chunk_words > target_words_per_file && length(current_split) > 0) {
      # Finalize current split
      splits <- append(splits, list(current_split))
      
      # Start new split with overlap from previous split
      current_split <- create_overlap_chunks(current_split, overlap_words)
      current_word_count <- sum(sapply(current_split, function(c) c$word_count %||% 0))
    }
    
    # Add current chunk to split
    current_split <- append(current_split, list(chunk))
    current_word_count <- current_word_count + chunk_words
  }
  
  # Add final split if it has content
  if(length(current_split) > 0) {
    splits <- append(splits, list(current_split))
  }
  
  return(splits)
}

create_overlap_chunks <- function(previous_chunks, overlap_words) {
  if(length(previous_chunks) == 0 || overlap_words == 0) return(list())
  
  # Take chunks from end of previous split to create overlap
  overlap_chunks <- list()
  word_count <- 0
  
  for(i in rev(seq_along(previous_chunks))) {
    chunk <- previous_chunks[[i]]
    chunk_words <- chunk$word_count %||% 0
    
    if(word_count + chunk_words <= overlap_words) {
      overlap_chunks <- c(list(chunk), overlap_chunks)  # Prepend to maintain order
      word_count <- word_count + chunk_words
    } else {
      break
    }
  }
  
  return(overlap_chunks)
}

create_split_file_content <- function(chunks, part_number, total_parts, file_word_count, target_words) {
  # Create header
  content <- c(
    "# Enhanced PDF Processing Results - GPT-4o Optimized",
    paste("# Part", part_number, "of", total_parts),
    paste("# Generated:", Sys.time()),
    paste("# File word count:", format(file_word_count, big.mark = ",")),
    paste("# Target words per file:", format(target_words, big.mark = ",")),
    paste("# Total chunks in this file:", length(chunks)),
    "",
    "# ===============================================",
    "# THREE-TIER OCR PROCESSING SUMMARY",
    "# ==============================================="
  )
  
  # Add tier statistics if available
  tier_info <- get_tier_stats_for_chunks(chunks)
  if(!is.null(tier_info)) {
    content <- c(content,
                 paste("# Lightning tier chunks:", tier_info$lightning_count),
                 paste("# Standard tier chunks:", tier_info$standard_count),
                 paste("# Intensive tier chunks:", tier_info$intensive_count),
                 paste("# Processing efficiency:", tier_info$efficiency_note)
    )
  }
  
  content <- c(content, "", "# ===============================================", "")
  
  # Add chunks
  for(i in seq_along(chunks)) {
    chunk <- chunks[[i]]
    
    # Create chunk header with tier information
    chunk_header <- paste0("## Chunk ", i, " (Part ", part_number, ")")
    
    # Add source file info
    if(!is.null(chunk$document_metadata$source_file)) {
      chunk_header <- paste0(chunk_header, " - Source: ", chunk$document_metadata$source_file)
    } else if(!is.null(chunk$metadata$source_file)) {
      chunk_header <- paste0(chunk_header, " - Source: ", chunk$metadata$source_file)
    }
    
    # Add tier information
    tier_used <- get_chunk_tier_info(chunk)
    if(!is.null(tier_used)) {
      chunk_header <- paste0(chunk_header, " [Tier: ", tier_used, "]")
    }
    
    # Add word count
    words <- chunk$word_count %||% length(strsplit(chunk$content, "\\s+")[[1]])
    chunk_header <- paste0(chunk_header, " (", words, " words)")
    
    content <- c(content, chunk_header, "", chunk$content, "")
  }
  
  return(content)
}

get_tier_stats_for_chunks <- function(chunks) {
  if(length(chunks) == 0) return(NULL)
  
  tiers <- sapply(chunks, get_chunk_tier_info)
  tier_counts <- table(tiers)
  
  list(
    lightning_count = sum(tiers == "lightning", na.rm = TRUE),
    standard_count = sum(tiers == "standard", na.rm = TRUE),
    intensive_count = sum(tiers == "intensive", na.rm = TRUE),
    efficiency_note = if(sum(tiers == "lightning", na.rm = TRUE) > 0) "10X speedup achieved" else "Standard processing"
  )
}

get_chunk_tier_info <- function(chunk) {
  # Try multiple locations for tier information
  tier <- NULL
  
  if(!is.null(chunk$document_metadata$processing_config$ocr_tier_used)) {
    tier <- chunk$document_metadata$processing_config$ocr_tier_used
  } else if(!is.null(chunk$metadata$tier_context)) {
    tier <- chunk$metadata$tier_context
  } else if(!is.null(chunk$metadata$processing_tier)) {
    tier <- chunk$metadata$processing_tier
  }
  
  return(tier %||% "unknown")
}

# ---- QA DIAGNOSTIC: MODULE COMPLETION ----
module_load_time$output_formatter_complete <- Sys.time()
load_duration <- as.numeric(difftime(module_load_time$output_formatter_complete, 
                                     module_load_time$output_formatter, units = "secs"))

message("✅ output_formatter.R module loaded successfully")
message("⏱️ Load time: ", round(load_duration, 3), " seconds")

# ---- MAIN EXPORT FUNCTION FOR PIPELINE ----
#' Main export function called by the processing pipeline
#' 
#' @param all_chunks List of all chunk objects
#' @param output_file Character string with output file path
#' @param zip_filename Character string with ZIP file name (optional)
#' @param format_style Character string specifying format style
#' @return Logical indicating success
export_results_legacy <- function(all_chunks, output_file, zip_filename = NULL, format_style = "llm_optimized") {
  
  message("💾 QA DIAGNOSTIC: Starting results export...")
  
  tryCatch({
    if(length(all_chunks) == 0) {
      message("⚠️ No chunks to export")
      writeLines("# No content chunks were generated.\n# This may indicate:\n# - PDF files contained no extractable text\n# - OCR processing failed\n# - Text extraction issues\n# - Processing configuration problems", output_file)
      return(TRUE)
    }
    
    # Generate comprehensive formatted output using existing sophisticated functions
    message("  📝 Generating comprehensive output...")
    
    # Create processing config from global CONFIG if available
    processing_config <- if(exists("CONFIG", envir = .GlobalEnv)) {
      get("CONFIG", envir = .GlobalEnv)
    } else {
      list(
        semantic_chunking = TRUE,
        enhanced_metadata = TRUE,
        semantic_threshold = 0.75,
        section_min_words = 200,
        section_max_words = 1500
      )
    }
    
    # Use sophisticated output generation
    output_content <- generate_comprehensive_output(
      all_chunks = all_chunks,
      successful_reads = list(), # Will be enhanced in future versions
      processing_config = processing_config,
      format_style = format_style
    )
    
    # Export to main file
    export_success <- export_to_file(output_content, output_file)
    
    if(export_success) {
      message("  ✅ Exported ", length(all_chunks), " chunks to ", basename(output_file))
      
      # Generate and display statistics
      stats <- generate_processing_statistics(all_chunks)
      display_processing_statistics(stats)
      
    } else {
      stop("Failed to export main output file")
    }
    
    message("DEBUG: zip_filename=", !is.null(zip_filename), ", all_chunks=", length(all_chunks), ", export_success=", export_success)

    # Create ZIP if requested
    
    cat("DEBUG: export_success =", export_success, "class =", class(export_success), "length =", length(export_success), "\n")
    
    if(!is.null(zip_filename) && length(all_chunks) > 0 && export_success) {
      message("  📦 Creating ZIP archive...")
      
      # Use sophisticated ZIP creation
      output_dir <- dirname(output_file)
      zip_result <- create_individual_chunk_files(
        all_chunks = all_chunks,
        output_dir = output_dir,
        format_style = format_style,
        create_zip = TRUE
      )
      
      # Rename to requested filename if different
      if(basename(zip_result) != zip_filename) {
        final_zip_path <- file.path(dirname(zip_result), zip_filename)
        file.rename(zip_result, final_zip_path)
        message("  ✅ Created ZIP file: ", zip_filename)
      }
    }
    
    message("✅ QA PASS: Results export completed successfully")
    return(TRUE)
    
  }, error = function(e) {
    message("❌ QA FAIL: Export failed - ", e$message)
    stop("Export failed: ", e$message)
  })
}

# ---- FINAL COMPATIBILITY SETUP ----
if(exists("export_orchestrator") && exists("export_results_legacy")) {
  # Create export_results as an alias to the orchestrator if it exists
  export_results <- function(all_chunks, CONFIG, pdf_results = NULL) {
    if(exists("export_orchestrator_enhanced")) {
      return(export_orchestrator_enhanced(all_chunks, CONFIG, pdf_results))
    } else {
      return(export_results_legacy(all_chunks, CONFIG$output_file))
    }
  }
} else {
  # Use legacy function as primary if no orchestrator
  export_results <- export_results_legacy
}

# ---- EXPORT MAIN FUNCTIONS ----
# Main functions that will be used by other modules
output_formatter_functions <- list(
  export_results_legacy = export_results_legacy,  # <-- Changed this line
  format_chunk_for_llm = format_chunk_for_llm,
  generate_comprehensive_output = generate_comprehensive_output,
  export_to_file = export_to_file,
  create_individual_chunk_files = create_individual_chunk_files,
  generate_processing_statistics = generate_processing_statistics,
  display_processing_statistics = display_processing_statistics
)


message("📋 Available functions: ", paste(names(output_formatter_functions), collapse = ", "))

# ================================================================================
# End of output_formatter.R module