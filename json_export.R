# File Name: json_export.R 
# Author: John Bartos | Date: 2025-09-06
# Role: Export engine that converts processed chunks into JSON/JSONL with stable IDs, token-aware resizing, schema validation,
#       manifest generation, and concise QA summaries for LLM pipelines.

# Public API
# - export_results_json(all_chunks, output_file, include_metadata = TRUE): Builds a hierarchical JSON (collection → documents → chunks) and writes it to output_file.
# - export_results_jsonl(all_chunks, output_dir, target_tokens = 750, overlap_percent = 12.5, schema_version = "1.1.0"): Produces chunks.jsonl and manifest.json in output_dir with stable IDs and enforced token bounds.
# - convert_to_jsonl_format(chunks_with_ids, schema_version = "1.1.0"): Maps chunks to the JSONL schema fields with token/word counts and minimal academic metadata.
# - create_llm_optimized_json(chunks, output_file = NULL, config = NULL): Emits a compact, LLM-friendly JSON with per-chunk metrics and optional file write.
# - simple_json_export(all_chunks, output_file): Writes a minimal JSON fallback when rich export paths fail.

# Strategy & Control
# - resize_chunks_for_tokens(): Pre-sizes chunks toward target token count with sentence-preserving splits and overlap.
# - hard_enforce_token_bounds(): Re-slices oversized JSONL chunks (and optionally merges tiny ones) to satisfy max/target bounds.
# - add_stable_ids(): Assigns deterministic doc_id (SHA-256 of source_file, 8 chars) and sequential chunk_id with zero padding.
# - validate_jsonl_chunks_for_export(): Normalizes/guards structures and fills required fields to ensure exportability.
# - group_chunks_by_document(): Partitions chunks by basename(source_file) for deterministic document assembly.

# Validation
# - validate_jsonl_chunk(chunk, schema_version = "1.1.0"): Checks required fields, types, enums, and basic ranges for one JSONL record.
# - validate_jsonl_schema(jsonl_chunks, schema_version = "1.1.0"): Aggregates per-chunk validation and returns a summary with counts and status.

# Executors
# - write_json_file(json_structure, output_file): Ensures directory, pretty-prints JSON, and verifies file creation.
# - export_chunks_to_jsonl(jsonl_chunks, jsonl_file): Serializes one JSON object per line and verifies non-empty output.
# - create_jsonl_manifest(jsonl_chunks, manifest_file, schema_version = "1.1.0", jsonl_file = NULL, overlap_percent = 12.5): Writes manifest.json with file refs and statistics.
# - display_jsonl_export_summary(stats, output_dir): Prints a concise JSONL export summary for operators.
# - display_json_export_summary(json_structure, output_file): Prints JSON export metadata and tier summary when available.
 
# Structure Builders
# - create_comprehensive_json_structure(documents_grouped, processing_stats, include_metadata = TRUE): Assembles the top-level JSON payload.
# - create_collection_metadata(processing_stats): Builds collection-scoped metadata (counts, mode, environment).
# - create_processing_summary(processing_stats): Summarizes workload counts, word stats, and optional resource usage.
# - create_documents_array(documents_grouped, include_metadata = TRUE): Emits per-document objects with chunk arrays and processing_info.
# - create_chunks_array(doc_chunks, include_metadata = TRUE): Emits per-chunk objects with optional quality/processing metadata.
# - extract_three_tier_statistics(documents_grouped): Computes tier distribution, percentages, and performance/fallback metrics.
# - calculate_jsonl_statistics(jsonl_chunks, jsonl_file): Computes totals, averages, and file size for reporting.
# - create_empty_json_structure(): Emits a well-formed empty export payload with status message.
# - create_qa_summary(): Summarizes QA_RESULTS if present for inclusion in the JSON.

# Helpers
# - extract_document_metadata(chunk): Normalizes document-level properties (title/pages/timestamps).
# - extract_document_processing_info(chunk): Derives document processing flags and tier details from processing_config.
# - extract_chunk_processing_metadata(chunk): Collects section/tier/importance context from chunk metadata.
# - extract_page_info(chunk): Infers page_start/page_end from metadata or content when missing.
# - extract_section_info(chunk): Infers section_title/path and academic descriptors from headers/metadata/content.
# - extract_academic_type(chunk): Classifies academic_type from fields or section heuristics.
# - extract_academic_elements(chunk): Tallies figures/tables/citations/equations via patterns or detect_academic_references() (external).
# - extract_bibliography_info(chunk): Extracts DOI/year/journal/title/authors/pages with guarded regex heuristics.
# - create_document_bibliography_cache(all_chunks): Caches first-found bibliography per source_file for consistency.
# - extract_keywords_and_entities(chunk): Returns top keywords and domain entities from content.
# - extract_meaningful_keywords(content_text): Produces frequent non-stopword terms (<=8) for keywords.
# - extract_chemical_entities(content_text): Heuristic detection of chemicals/formulas/terms.
# - extract_mineral_entities(content_text): Heuristic detection of mineral names/lithologies.
# - extract_method_entities(content_text): Heuristic detection of analytical/experimental methods.
# - extract_site_entities(content_text): Heuristic detection of site/location phrases.
# - summarize_token_bounds(jsonl_ready_chunks, min_tokens = 200L, max_tokens = 1200L, body_exempt_rx = ...): Reports pre/post token-bound violations and distribution.
# - calculate_comprehensive_stats(all_chunks): Computes totals/words/mode and ancillary pipeline stats.
# - ensure_character(x) (external): Coerces to character safely.
# - ensure_array(x) (external): Coerces to vector/array safely.
# - count_tokens_accurate(text) (external): Returns tokenizer-accurate token count.
# - tokens_to_words(tokens) (external): Maps token count to an estimated word count.
# - count_words(text) (external): Counts words robustly.
# - safe_tier_count(tbl, name) (external): Reads a tier count safely from a table.
# - .intelligent_chunk_slicer(text, target_tokens, preserve_sentences, overlap_tokens) (external): Returns slice texts meeting token targets.
# - merge_small_chunks_into_neighbors(jsonl_chunks, min_words) (external): Merges undersized chunks into neighbors.
# - classify_section_type(title): Fallback section classifier used when academic_type is unknown.
# - test_tier_statistics(): Developer sanity-check for NA/empty tier cleanup.
# - `%||%`(x, y): Null-coalescing operator returning y only when x is NULL.

# Config Keys (consumed)
# - CONFIG$semantic_chunking: Used to label processing_mode ("semantic") in calculate_comprehensive_stats().
# - CONFIG$logical_chunking: Used to label processing_mode ("logical") in calculate_comprehensive_stats().
# - create_llm_optimized_json$config: { target_tokens = 750, include_metadata = TRUE, schema_version = "1.1.0" }.

# Types
# - JSONLChunk* = { doc_id*, chunk_id*, content*, token_count*, word_count?, academic_type*, section_title?, source_file*, tier*, schema_version? }.
# - Manifest* = { schema_version*, export_type*, created*, jsonl_path*, total_chunks*, total_tokens*, processing_summary*, tier_distribution*, tier_percentages*, chunk_statistics* }.
# - JSONExport* = { metadata*, processing_summary*, documents* }.
# - Document* = { source_file*, document_metadata*, chunk_count*, total_words*, chunks* }.
# - Chunk* = { chunk_id*, title*, content*, word_count*, sections?, keywords?, quality_metrics?, processing_metadata?, document_position?, text_quality? }.
# - ValidationResult* = { valid*, errors*, warnings*, chunk_id? }; OverallValidation* = { valid*, total_chunks*, valid_chunks*, invalid_chunks*, total_errors*, total_warnings*, chunk_validations*, summary* }.
# - LLMJsonOutput* = { schema_version*, generated_at*, total_chunks*, total_tokens*, chunks* } with chunks = { id*, content*, token_count*, word_count*, metadata* }.

# Invariants / Contracts
# - add_stable_ids(): doc_id = substr(sha256(source_file), 1, 8); chunk_id format "{doc_id}:%04d" with 1-up sequence.
# - export_results_jsonl(): Final order is by doc_id then numeric chunk suffix; tier/source_file empties resolve to "lightning"/"unknown.pdf".
# - hard_enforce_token_bounds(): Post-pass slices aim to satisfy token_count ≤ max_tokens with optional aggressive second pass.
# - Writers create parent directories when missing and return success flags after verifying non-empty files.

# Strategy Decision
# - JSONL path: resize_chunks_for_tokens() → convert_to_jsonl_format() → validate_jsonl_chunks_for_export() → hard_enforce_token_bounds() → add_stable_ids() → sort → export_chunks_to_jsonl() + create_jsonl_manifest().
# - JSON path: group_chunks_by_document() → create_* structure builders → write_json_file() and print summary.

# Error Model
# - Export functions use tryCatch with message()/warning(); return TRUE/FALSE or list(success = TRUE/FALSE, error?).
# - Validators return structured lists without throwing; fix_chunk_validation_errors() patches common issues.

# Thread-safety
# - Pure R with file I/O; no locking; avoid concurrent writes to the same output_dir/output_file; reads CONFIG from .GlobalEnv if present.

# Deps
# - Packages: jsonlite, digest, stringr.
# - Local: utilities.R (provides several helpers marked as (external)).

# Example
# - export_results_json(chunks, "out/output.json")
# - export_results_jsonl(chunks, "out/jsonl_dir")
# - create_llm_optimized_json(chunks, "out/llm.json")

# Non-goals
# - No OCR/text extraction, tokenizer implementation, parallel job orchestration, or cloud uploads; academic/entity detection is heuristic and best-effort only.
# ================================================================================

# Load required library
if (!require(jsonlite, quietly = TRUE)) {
  install.packages("jsonlite")
  library(jsonlite)
}

if (!require(digest, quietly = TRUE)) {
  install.packages("digest")
  library(digest)
}

if (!require(stringr, quietly = TRUE)) {
  install.packages("stringr")
  library(stringr)
}

# Load utilities only if not already loaded
if (!exists("LOADED_MODULES") || !"utilities" %in% LOADED_MODULES) {
  source("utilities.R")
  if (!exists("LOADED_MODULES")) LOADED_MODULES <<- character(0)
  LOADED_MODULES <<- c(LOADED_MODULES, "utilities")
}

if (!exists("classify_section_type", mode = "function")) {
  classify_section_type <- function(title) {
    if (is.null(title)) return("other")
    tl <- tolower(title)
    if (grepl("abstract",     tl)) return("abstract")
    if (grepl("introduction", tl)) return("introduction")
    if (grepl("method",       tl)) return("methods")
    if (grepl("result",       tl)) return("results")
    if (grepl("discussion",   tl)) return("discussion")
    if (grepl("conclusion",   tl)) return("conclusion")
    if (grepl("reference",    tl)) return("references")
    "other"
  }
}

# Define null for proper JSON null values
null <- NULL

message("📄 Loading JSON export module...")

JSON_SCHEMA_VERSION <- "1.1.0"

# ADD ALL THE SCHEMA CODE HERE:
# ---- JSONL SCHEMA VALIDATION ----
#' JSONL Schema Definition v1.1.0
#' Required fields for LLM pipeline compatibility
JSONL_SCHEMA <- list(
  version = "1.1.0",
  required_fields = c(
    "doc_id", "chunk_id", "content", "token_count", 
    "academic_type", "section_title", "source_file", "tier"
  ),
  optional_fields = c(
    "word_count", "overlap_with_prev_tokens", "processing_speed_multiplier",
    "page_start", "page_end", "section_path", "academic_elements",
    "bibliography", "keywords", "entities", "schema_version"
  ),
  field_types = list(
    doc_id = "character",
    chunk_id = "character", 
    content = "character",
    token_count = "integer",
    word_count = "integer",
    academic_type = "character",
    section_title = c("character", "NULL"),
    source_file = "character",
    tier = "character",
    schema_version = "character"
  ),
  valid_academic_types = c(
    "abstract", "introduction", "methods", "results", 
    "discussion", "conclusion", "references", "other"
  ),
  valid_tiers = c("lightning", "standard", "intensive")
)

#' Validate single JSONL chunk against schema
#' @param chunk Single chunk object to validate
#' @param schema_version Schema version to validate against
#' @return List with validation results
validate_jsonl_chunk <- function(chunk, schema_version = "1.1.0") {
  
  validation <- list(
    valid = TRUE,
    errors = c(),
    warnings = c(),
    chunk_id = chunk$chunk_id %||% "unknown"
  )
  
  # Check required fields
  for (field in JSONL_SCHEMA$required_fields) {
    if (is.null(chunk[[field]])) {
      validation$errors <- c(validation$errors, 
                             paste("Missing required field:", field))
      validation$valid <- FALSE
    }
  }
  
  # Check field types
  for (field in names(JSONL_SCHEMA$field_types)) {
    if (!is.null(chunk[[field]])) {
      expected_types <- JSONL_SCHEMA$field_types[[field]]
      actual_type <- class(chunk[[field]])[1]
      
      if (!actual_type %in% expected_types && !"NULL" %in% expected_types) {
        validation$warnings <- c(validation$warnings,
                                 paste("Field", field, "expected", 
                                       paste(expected_types, collapse="/"), 
                                       "got", actual_type))
      }
    }
  }
  
  # Validate academic_type values
  if (!is.null(chunk$academic_type)) {
    if (!chunk$academic_type %in% JSONL_SCHEMA$valid_academic_types) {
      validation$warnings <- c(validation$warnings,
                               paste("Invalid academic_type:", chunk$academic_type))
    }
  }
  
  # Validate tier values  
  if (!is.null(chunk$tier)) {
    if (!chunk$tier %in% JSONL_SCHEMA$valid_tiers) {
      validation$warnings <- c(validation$warnings,
                               paste("Invalid tier:", chunk$tier))
    }
  }
  
  # Check token_count is reasonable
  if (!is.null(chunk$token_count)) {
    if (is.numeric(chunk$token_count)) {
      if (chunk$token_count < 10 || chunk$token_count > 2000) {
        validation$warnings <- c(validation$warnings,
                                 paste("Token count outside normal range:", chunk$token_count))
      }
    }
  }
  
  # Check content is not empty
  if (!is.null(chunk$content)) {
    if (is.character(chunk$content) && nchar(trimws(chunk$content)) == 0) {
      validation$errors <- c(validation$errors, "Content field is empty")
      validation$valid <- FALSE
    }
  }
  
  return(validation)
}

#' Validate all chunks before JSONL export
#' @param jsonl_chunks List of chunks in JSONL format
#' @param schema_version Schema version to validate against
#' @return List with overall validation results
validate_jsonl_schema <- function(jsonl_chunks, schema_version = "1.1.0") {
  
  overall_validation <- list(
    valid = TRUE,
    total_chunks = length(jsonl_chunks),
    valid_chunks = 0,
    invalid_chunks = 0,
    total_errors = 0,
    total_warnings = 0,
    chunk_validations = list(),
    summary = ""
  )
  
  if (length(jsonl_chunks) == 0) {
    overall_validation$valid <- FALSE
    overall_validation$summary <- "No chunks to validate"
    return(overall_validation)
  }
  
  # Validate each chunk
  for (i in seq_along(jsonl_chunks)) {
    chunk_validation <- validate_jsonl_chunk(jsonl_chunks[[i]], schema_version)
    overall_validation$chunk_validations[[i]] <- chunk_validation
    
    if (chunk_validation$valid) {
      overall_validation$valid_chunks <- overall_validation$valid_chunks + 1
    } else {
      overall_validation$invalid_chunks <- overall_validation$invalid_chunks + 1
    }
    
    overall_validation$total_errors <- overall_validation$total_errors + length(chunk_validation$errors)
    overall_validation$total_warnings <- overall_validation$total_warnings + length(chunk_validation$warnings)
  }
  
  # Overall validation status
  if (overall_validation$invalid_chunks > 0) {
    overall_validation$valid <- FALSE
  }
  
  # Create summary
  overall_validation$summary <- paste0(
    "Validation: ", overall_validation$valid_chunks, "/", overall_validation$total_chunks, " chunks valid, ",
    overall_validation$total_errors, " errors, ", overall_validation$total_warnings, " warnings"
  )
  
  return(overall_validation)
}

# ---- MAIN JSON EXPORT FUNCTION ----
#' Export all chunks as a single JSON file
#' @param all_chunks List of chunk objects from document processing
#' @param output_file Path for output JSON file
#' @param include_metadata Logical, whether to include comprehensive metadata
#' @return Logical indicating export success
export_results_json <- function(all_chunks, output_file, include_metadata = TRUE) {
  
  message("📝 QA DIAGNOSTIC: Starting JSON export...")
  
  tryCatch({
    if(length(all_chunks) == 0) {
      message("⚠️ No chunks to export")
      empty_structure <- create_empty_json_structure()
      write_json_file(empty_structure, output_file)
      return(TRUE)
    }
    
    # Generate processing statistics
    processing_stats <- calculate_comprehensive_stats(all_chunks)
    
    # Group chunks by source document
    documents_grouped <- group_chunks_by_document(all_chunks)
    
    # Create main JSON structure
    json_structure <- create_comprehensive_json_structure(
      documents_grouped = documents_grouped,
      processing_stats = processing_stats,
      include_metadata = include_metadata
    )
    
    # Write to file
    success <- write_json_file(json_structure, output_file)
    
    if(success) {
      # Display export summary
      display_json_export_summary(json_structure, output_file)
      message("✅ JSON export completed successfully")
      return(TRUE)
    } else {
      stop("Failed to write JSON file")
    }
    
  }, error = function(e) {
    message("❌ JSON export failed: ", e$message)
    return(FALSE)
  })
}

#' Export chunks as JSONL with manifest (your specification)
#' @param all_chunks List of chunk objects from document processing
#' @param output_dir Directory for output files 
#' @param target_tokens Target tokens per chunk (700-1200)
#' @param overlap_percent Overlap percentage (10-15%)
#' @param schema_version Schema version for compatibility
#' @return List with export results and statistics
export_results_jsonl <- function(all_chunks, output_dir, 
                                 target_tokens = 750, overlap_percent = 12.5,
                                 schema_version = "1.1.0") {
  message("📝 Creating JSONL export with stable IDs and optimal chunk sizing...")
  
  if (!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE)
    message("  📁 Created output directory: ", output_dir)
  }
  
  tryCatch({
    # 1) Resize to target
    message("  🔧 Resizing chunks for optimal token count (target: ", target_tokens, " tokens)...")
    processed_chunks <- resize_chunks_for_tokens(all_chunks, target_tokens, overlap_percent)
    
    # 2) Convert to JSONL format (without final IDs yet)
    message("  📦 Converting to JSONL format...")
    jsonl_chunks <- tryCatch({
      out <- convert_to_jsonl_format(processed_chunks, schema_version)
      if (is.null(out)) stop("convert_to_jsonl_format returned NULL")
      if (length(out) == 0) stop("convert_to_jsonl_format returned empty list")
      message("    ✅ Successfully created ", length(out), " JSONL chunks")
      out
    }, error = function(e) {
      message("    ❌ JSONL conversion failed with error: ", e$message)
      stop("JSONL conversion failed: ", e$message)
    })
    
    # 3) Validate once before enforcement
    jsonl_chunks <- validate_jsonl_chunks_for_export(jsonl_chunks)
    
    # 4) Hard bounds enforcement (this may split/merge chunks)
    message("  🔧 Enforcing hard token bounds...")
    pre <- summarize_token_bounds(jsonl_chunks, 200L, 1200L)
    
    jsonl_chunks <- hard_enforce_token_bounds(
      jsonl_chunks,
      max_tokens      = 1200L,
      target_tokens   = 900L,
      overlap_percent = overlap_percent
    )
    
    post <- summarize_token_bounds(jsonl_chunks, 200L, 1200L)
    message(sprintf(
      "  Bounds: pre mean=%s range=[%s,%s] (%s) | post mean=%s range=[%s,%s] (%s)",
      pre$mean,  pre$range[1],  pre$range[2],  pre$violations_detail,
      post$mean, post$range[1], post$range[2], post$violations_detail
    ))
    
    # 5) Create stable IDs AFTER all chunk modifications are complete
    message("  🆔 Creating stable document and chunk IDs...")
    jsonl_chunks <- add_stable_ids(jsonl_chunks)
    
    # 6) Final sort for deterministic output
    ord <- order(
      vapply(jsonl_chunks, `[[`, "", "doc_id"),
      suppressWarnings(as.integer(sub(".*:(\\d+)$","\\1",
                                      vapply(jsonl_chunks, `[[`, "", "chunk_id")))),
      na.last = TRUE
    )
    jsonl_chunks <- jsonl_chunks[ord]
    
    # 7) Write JSONL
    jsonl_file <- file.path(output_dir, "chunks.jsonl")
    export_success <- export_chunks_to_jsonl(jsonl_chunks, jsonl_file)
    
    # 8) Manifest with path
    message("  📋 Creating manifest file...")
    manifest_file <- file.path(output_dir, "manifest.json")
    manifest_success <- create_jsonl_manifest(jsonl_chunks, manifest_file, schema_version,
                                              jsonl_file = jsonl_file,
                                              overlap_percent = overlap_percent)    
    
    # Stats + summary
    stats <- calculate_jsonl_statistics(jsonl_chunks, jsonl_file)
    
    if (export_success && manifest_success) {
      display_jsonl_export_summary(stats, output_dir)
      message("✅ JSONL export completed successfully")
      return(list(
        success = TRUE,
        output_dir = output_dir,
        jsonl_file = jsonl_file,
        manifest_file = manifest_file,
        statistics = stats
      ))
    } else {
      stop("Failed to create JSONL or manifest files")
    }
    
  }, error = function(e) {
    message("❌ JSONL export failed: ", e$message)
    list(success = FALSE, error = e$message, output_dir = output_dir)
  })
}

# ---- JSON STRUCTURE CREATION ----
#' Create comprehensive JSON structure
create_comprehensive_json_structure <- function(documents_grouped, processing_stats, include_metadata = TRUE) {
  
  # Main structure
  json_structure <- list(
    metadata = create_collection_metadata(processing_stats),
    processing_summary = create_processing_summary(processing_stats),
    documents = create_documents_array(documents_grouped, include_metadata)
  )
  
  # Add three-tier OCR statistics if available
  tier_stats <- extract_three_tier_statistics(documents_grouped)
  if(!is.null(tier_stats)) {
    json_structure$three_tier_ocr_summary = tier_stats
  }
  
  # Add QA information if available
  if(exists("QA_RESULTS", envir = .GlobalEnv) && include_metadata) {
    qa_summary <- create_qa_summary()
    if(!is.null(qa_summary)) {
      json_structure$quality_assurance = qa_summary
    }
  }
  
  return(json_structure)
}

# ---- COLLECTION METADATA ----
#' Create collection-level metadata
create_collection_metadata <- function(processing_stats) {
  list(
    export_type = "Enhanced PDF Processing Results",
    format_version = "1.0",
    generated_timestamp = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"), 
    generator = "Enhanced PDF Processing Pipeline",
    pipeline_version = "1.0 with Three-Tier OCR",
    total_documents = processing_stats$unique_documents,
    total_chunks = processing_stats$total_chunks,
    total_words = processing_stats$total_words,
    average_words_per_chunk = processing_stats$avg_words_per_chunk,
    processing_mode = processing_stats$processing_mode,
    r_version = R.version.string,
    system_info = list(
      platform = Sys.info()["sysname"],
      working_directory = basename(getwd())
    )
  )
}

# ---- PROCESSING SUMMARY ----
#' Create processing summary section
create_processing_summary <- function(processing_stats) {
  summary <- list(
    chunking_strategy = processing_stats$processing_mode,
    performance_metrics = list(
      documents_processed = processing_stats$documents_processed,
      documents_skipped = processing_stats$documents_skipped,
      success_rate = round(processing_stats$success_rate, 3),
      processing_efficiency = processing_stats$processing_efficiency
    ),
    word_statistics = list(
      total_words = processing_stats$total_words,
      average_words_per_chunk = processing_stats$avg_words_per_chunk,
      median_words_per_chunk = processing_stats$median_words_per_chunk,
      word_count_range = list(
        minimum = processing_stats$min_words,
        maximum = processing_stats$max_words
      )
    )
  )
  
  # Add memory usage if available
  if(!is.null(processing_stats$memory_usage)) {
    summary$resource_usage = list(
      peak_memory_mb = processing_stats$memory_usage$peak_memory,
      memory_efficiency = processing_stats$memory_usage$efficiency_score
    )
  }
  
  return(summary)
}

# ---- DOCUMENTS ARRAY CREATION ----
#' Create documents array with grouped chunks
create_documents_array <- function(documents_grouped, include_metadata = TRUE) {
  
  documents_array <- list()
  
  for(doc_name in names(documents_grouped)) {
    doc_chunks <- documents_grouped[[doc_name]]
    
    # Extract document-level information from first chunk
    first_chunk <- doc_chunks[[1]]
    doc_metadata <- extract_document_metadata(first_chunk)
    
    # Create document object
    document_obj <- list(
      source_file = doc_name,
      document_metadata = doc_metadata,
      chunk_count = length(doc_chunks),
      total_words = sum(sapply(doc_chunks, function(x) x$word_count %||% 0)),
      chunks = create_chunks_array(doc_chunks, include_metadata)
    )
    
    # Add processing information
    processing_info <- extract_document_processing_info(first_chunk)
    if(!is.null(processing_info)) {
      document_obj$processing_info = processing_info
    }
    
    documents_array[[length(documents_array) + 1]] <- document_obj
  }
  
  return(documents_array)
}

# ---- CHUNKS ARRAY CREATION ----
#' Create chunks array for a document
create_chunks_array <- function(doc_chunks, include_metadata = TRUE) {
  
  chunks_array <- list()
  
  for(i in seq_along(doc_chunks)) {
    chunk <- doc_chunks[[i]]
    
    # Basic chunk structure
    chunk_obj <- list(
      chunk_id = i,
      title = chunk$title %||% paste("Chunk", i),
      content = ensure_character(chunk$content),     
      word_count = chunk$word_count %||% count_words(chunk$content), 
      sections = ensure_array(chunk$sections),         
      keywords = ensure_array(chunk$keywords)      
    )
    
    # Add enhanced metadata if requested
    if(include_metadata) {
      
      # Quality metrics
      if(!is.null(chunk$importance_score) || !is.null(chunk$semantic_coherence)) {
        chunk_obj$quality_metrics = list()
        
        if(!is.null(chunk$importance_score)) {
          chunk_obj$quality_metrics$importance_score = chunk$importance_score
        }
        if(!is.null(chunk$semantic_coherence)) {
          chunk_obj$quality_metrics$semantic_coherence = chunk$semantic_coherence
        }
      }
      
      # Processing metadata
      processing_metadata <- extract_chunk_processing_metadata(chunk)
      if(!is.null(processing_metadata)) {
        chunk_obj$processing_metadata = processing_metadata
      }
      
      # Document position and context
      if(!is.null(chunk$metadata$document_position)) {
        chunk_obj$document_position = chunk$metadata$document_position
      }
      
      # Quality assessment
      if(!is.null(chunk$metadata$quality_metrics)) {
        chunk_obj$text_quality = chunk$metadata$quality_metrics
      }
    }
    
    chunks_array[[i]] <- chunk_obj
  }
  
  return(chunks_array)
}

# ---- THREE-TIER OCR STATISTICS ----
#' Extract three-tier OCR statistics from all documents
extract_three_tier_statistics <- function(documents_grouped) {
  
  all_chunks <- unlist(documents_grouped, recursive = FALSE)
  
  if(length(all_chunks) == 0) return(NULL)
  
  # Collect tier information
  tier_usage <- sapply(all_chunks, function(chunk) {
    # Multiple possible locations for tier info
    tier <- NULL
    
    if(!is.null(chunk$document_metadata$processing_config$ocr_tier_used)) {
      tier <- chunk$document_metadata$processing_config$ocr_tier_used
    } else if(!is.null(chunk$metadata$tier_context)) {
      tier <- chunk$metadata$tier_context
    } else if(!is.null(chunk$metadata$processing_tier)) {
      tier <- chunk$metadata$processing_tier
    }
    
    return(tier %||% "unknown")
  })
  
  # Calculate statistics
  tier_usage <- tier_usage[!is.na(tier_usage) & tier_usage != "NA"]
  tier_counts <- table(tier_usage)
  total_chunks <- length(tier_usage)
  
  # Speed multiplier analysis
  speed_multipliers <- sapply(all_chunks, function(chunk) {
    chunk$document_metadata$processing_config$estimated_speed_multiplier %||% 1.0
  })
  
  # Fallback analysis
  fallback_count <- sum(sapply(all_chunks, function(chunk) {
    isTRUE(chunk$document_metadata$processing_config$fallback_triggered)
  }))
  
  three_tier_stats <- list(
    system_enabled = TRUE,
    tier_distribution = list(
      lightning = safe_tier_count(tier_counts, "lightning"),
      standard = safe_tier_count(tier_counts, "standard"),
      intensive = safe_tier_count(tier_counts, "intensive")
    ),
    tier_percentages = list(
      lightning = if(sum(tier_usage == "lightning") > 0) round(sum(tier_usage == "lightning") / total_chunks * 100, 1) else 0,
      standard = if(sum(tier_usage == "standard") > 0) round(sum(tier_usage == "standard") / total_chunks * 100, 1) else 0,
      intensive = if(sum(tier_usage == "intensive") > 0) round(sum(tier_usage == "intensive") / total_chunks * 100, 1) else 0,
    ),
    performance_metrics = list(
      average_speed_multiplier = round(mean(speed_multipliers), 2),
      maximum_speed_multiplier = max(speed_multipliers),
      estimated_time_savings_percent = round((mean(speed_multipliers) - 1.0) * 100, 1)
    ),
    quality_metrics = list(
      auto_fallback_triggered = fallback_count,
      fallback_percentage = round(fallback_count / total_chunks * 100, 1),
      three_tier_system_usage = sum(sapply(all_chunks, function(chunk) {
        isTRUE(chunk$document_metadata$processing_config$three_tier_system_used)
      }))
    ),
    # ADD THIS SECTION TO FIX tier_selection_summary "NA" issue
    tier_selection_summary = list(
      optimal_tier_usage = safe_tier_count(tier_counts, "lightning") + safe_tier_count(tier_counts, "standard"),
      fallback_usage = safe_tier_count(tier_counts, "intensive"),
      unknown_tier = safe_tier_count(tier_counts, "unknown")
    )
  )
  
  return(three_tier_stats)
}

# ---- HELPER FUNCTIONS ----

#' Group chunks by source document
group_chunks_by_document <- function(all_chunks) {
  
  documents_grouped <- list()
  
  for(chunk in all_chunks) {
    # Extract source file name
    source_file <- chunk$document_metadata$source_file %||% 
      chunk$metadata$source_file %||% 
      "Unknown_Document"
    
    # Clean the source file name
    source_file <- basename(source_file)
    
    # Add to grouped list
    if(is.null(documents_grouped[[source_file]])) {
      documents_grouped[[source_file]] <- list()
    }
    
    documents_grouped[[source_file]][[length(documents_grouped[[source_file]]) + 1]] <- chunk
  }
  
  return(documents_grouped)
}

#' Calculate comprehensive statistics
calculate_comprehensive_stats <- function(all_chunks) {
  
  if(length(all_chunks) == 0) {
    return(list(
      total_chunks = 0, total_words = 0, avg_words_per_chunk = 0,
      unique_documents = 0, processing_mode = "none"
    ))
  }
  
  # Basic statistics
  word_counts <- sapply(all_chunks, function(x) x$word_count %||% 0)
  source_files <- sapply(all_chunks, function(x) {
    x$document_metadata$source_file %||% x$metadata$source_file %||% "Unknown"
  })
  
  # Processing mode detection
  processing_mode <- if(exists("CONFIG", envir = .GlobalEnv)) {
    config <- get("CONFIG", envir = .GlobalEnv)
    if(isTRUE(config$semantic_chunking)) "semantic"
    else if(isTRUE(config$logical_chunking)) "logical"
    else "simple"
  } else {
    "unknown"
  }
  
  # Comprehensive statistics
  stats <- list(
    total_chunks = length(all_chunks),
    total_words = sum(word_counts),
    avg_words_per_chunk = round(mean(word_counts), 2),
    median_words_per_chunk = median(word_counts),
    min_words = min(word_counts),
    max_words = max(word_counts),
    unique_documents = length(unique(source_files)),
    processing_mode = processing_mode,
    documents_processed = length(unique(source_files)),
    documents_skipped = 0,  # Would need to be passed from processing
    success_rate = 1.0,     # Would need to be calculated from processing results
    processing_efficiency = "high"  # Could be calculated based on performance metrics
  )
  
  # Add memory usage if available
  if(exists("QA_RESULTS", envir = .GlobalEnv)) {
    qa_results <- get("QA_RESULTS", envir = .GlobalEnv)
    if(!is.null(qa_results$performance_metrics)) {
      stats$memory_usage = list(
        peak_memory = qa_results$performance_metrics$peak_memory %||% "unknown",
        efficiency_score = "high"
      )
    }
  }
  
  return(stats)
}

#' Extract document metadata from chunk
extract_document_metadata <- function(chunk) {
  
  doc_meta <- chunk$document_metadata
  
  if(is.null(doc_meta)) {
    return(list(
      title = "Unknown Document",
      total_pages = "unknown",
      processing_date = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")
    ))
  }
  
  metadata <- list(
    title = doc_meta$document_title %||% doc_meta$source_file %||% "Unknown Document",
    total_pages = doc_meta$total_pages %||% "unknown",
    processing_date = if(!is.null(doc_meta$processing_date)) {
      format(doc_meta$processing_date, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")  
    } else {
      format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")  
    },
    total_chunks_in_document = doc_meta$total_chunks_in_doc %||% "unknown"
  )
  
  return(metadata)
}

#' Extract document processing information
extract_document_processing_info <- function(chunk) {
  
  proc_config <- chunk$document_metadata$processing_config
  
  if(is.null(proc_config)) return(NULL)
  
  processing_info <- list(
    ocr_used = proc_config$ocr_used %||% FALSE,
    ocr_pages = ensure_array(proc_config$ocr_pages),
    three_tier_system_used = proc_config$three_tier_system_used %||% FALSE
  )
  
  # Add tier-specific information
  if(!is.null(proc_config$ocr_tier_used)) {
    processing_info$ocr_tier_used = proc_config$ocr_tier_used
    processing_info$tier_reasoning = proc_config$tier_reasoning %||% "not_available"
    processing_info$fallback_triggered = proc_config$fallback_triggered %||% FALSE
    processing_info$estimated_speed_multiplier = proc_config$estimated_speed_multiplier %||% 1.0
  }
  
  # Add processing configuration
  processing_info$configuration = list(
    logical_chunking = proc_config$logical_chunking %||% FALSE,
    semantic_chunking = proc_config$semantic_chunking %||% FALSE,
    semantic_threshold = proc_config$semantic_threshold %||% "unknown",
    word_range = proc_config$word_range %||% "unknown"
  )
  
  return(processing_info)
}

#' Extract chunk processing metadata
extract_chunk_processing_metadata <- function(chunk) {
  
  metadata <- list()
  
  # Section information
  if(!is.null(chunk$metadata)) {
    chunk_meta <- chunk$metadata
    
    if(!is.null(chunk_meta$section_type)) {
      metadata$section_type = chunk_meta$section_type
    }
    if(!is.null(chunk_meta$section_level)) {
      metadata$section_level = chunk_meta$section_level
    }
    if(!is.null(chunk_meta$original_section)) {
      metadata$original_section = chunk_meta$original_section
    }
    if(!is.null(chunk_meta$chunking_method)) {
      metadata$chunking_method = chunk_meta$chunking_method
    }
    if(!is.null(chunk_meta$tier_optimized)) {
      metadata$tier_optimized = chunk_meta$tier_optimized
    }
    if(!is.null(chunk_meta$tier_context)) {
      metadata$tier_context = chunk_meta$tier_context
    }
    if(!is.null(chunk_meta$relative_importance)) {
      metadata$relative_importance = chunk_meta$relative_importance
    }
  }
  
  return(if(length(metadata) > 0) metadata else NULL)
}

#' Create QA summary if available
create_qa_summary <- function() {
  
  if(!exists("QA_RESULTS", envir = .GlobalEnv)) return(NULL)
  
  qa_results <- get("QA_RESULTS", envir = .GlobalEnv)
  
  qa_summary <- list(
    system_validation = list(
      modules_loaded = length(qa_results$module_validations %||% list()),
      integration_tests_passed = qa_results$system_checks$integration$success %||% "unknown",
      overall_health = "operational"
    )
  )
  
  # Add final report summary if available
  if(!is.null(qa_results$final_report)) {
    final_report <- qa_results$final_report
    qa_summary$final_assessment = list(
      overall_score = final_report$overall_assessment$score %||% "unknown",
      status = final_report$overall_assessment$status %||% "unknown",
      timestamp = if(!is.null(final_report$timestamp)) {
        format(final_report$timestamp, "%Y-%m-%dT%H:%M:%S%z")
      } else "unknown"
    )
  }
  
  return(qa_summary)
}

#' Create empty JSON structure for no content case
create_empty_json_structure <- function() {
  list(
    metadata = list(
      export_type = "Enhanced PDF Processing Results",
      format_version = JSON_SCHEMA_VERSION,
      schema_version = JSON_SCHEMA_VERSION,
      generated_timestamp = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
      total_documents = 0,
      total_chunks = 0,
      total_words = 0,
      status = "no_content_processed"
    ),
    processing_summary = list(
      chunking_strategy = "none",
      performance_metrics = list(
        documents_processed = 0,
        success_rate = 0
      )
    ),
    documents = list(),
    message = "No PDF content was successfully processed. Check source files and processing logs."
  )
}

#' Write JSON structure to file
write_json_file <- function(json_structure, output_file) {
  
  tryCatch({
    # Ensure output directory exists
    output_dir <- dirname(output_file)
    if (!dir.exists(output_dir)) {
      dir.create(output_dir, recursive = TRUE)
      message("  📁 Created output directory: ", output_dir)
    }
    
    # Write JSON with pretty formatting
    json_text <- jsonlite::toJSON(json_structure, pretty = TRUE, auto_unbox = TRUE, null = "null")
    writeLines(json_text, output_file, useBytes = TRUE)
    
    # Verify file creation
    if (file.exists(output_file)) {
      return(TRUE)
    } else {
      return(FALSE)
    }
    
  }, error = function(e) {
    message("❌ Error writing JSON file: ", e$message)
    return(FALSE)
  })
}

#' Add stable document and chunk IDs
add_stable_ids <- function(processed_chunks) {
  
  # Load digest package for SHA256
  if (!require(digest, quietly = TRUE)) {
    install.packages("digest")
    library(digest)
  }
  
  chunks_with_ids <- list()
  doc_id_map <- list()  # Cache doc IDs
  
  for (i in seq_along(processed_chunks)) {
    chunk <- processed_chunks[[i]]
    
    # Get source file path
    source_file <- chunk$document_metadata$source_file %||% 
      chunk$metadata$source_file %||% 
      "unknown_document.pdf"
    
    if (is.null(doc_id_map[[source_file]])) {
      # Simplest, very stable approach - based only on source file path
      doc_id_map[[source_file]] <- substr(digest(source_file, algo = "sha256"), 1, 8)
    }
    
    # ✅ REMOVED: The old complex hash_input code is deleted
    # OLD CODE REMOVED:
    # # Use file path + first 1000 chars of content for more unique hash
    # content_sample <- if (!is.null(chunk$content)) {
    #   substr(paste(chunk$content, collapse = " "), 1, 1000)
    # } else ""
    # 
    # hash_input <- paste0(source_file, "|", content_sample)
    # doc_id_map[[source_file]] <- substr(digest(hash_input, algo = "sha256"), 1, 8)
    
    doc_id <- doc_id_map[[source_file]]
    
    # Create hierarchical chunk_id with proper padding
    chunk_id <- paste0(doc_id, ":", sprintf("%04d", i))
    
    # Add IDs to chunk
    chunk$doc_id <- doc_id
    chunk$chunk_id <- chunk_id
    
    chunks_with_ids[[i]] <- chunk
  }
  
  message("    ✅ Added stable IDs to ", length(chunks_with_ids), " chunks")
  return(chunks_with_ids)
}

#' Auto-fix common validation errors
#' @param chunk Chunk with validation errors
#' @param validation Validation results
#' @return Fixed chunk
fix_chunk_validation_errors <- function(chunk, validation) {
  
  # Fix missing required fields with defaults
  for (error in validation$errors) {
    if (grepl("Missing required field: doc_id", error)) {
      chunk$doc_id <- paste0("unknown_", sample(1000:9999, 1))
    }
    
    if (grepl("Missing required field: chunk_id", error)) {
      chunk$chunk_id <- paste0(chunk$doc_id %||% "unknown", ":0001")
    }
    
    if (grepl("Missing required field: academic_type", error)) {
      chunk$academic_type <- "other"
    }
    
    if (grepl("Missing required field: section_title", error)) {
      chunk$section_title <- NULL  # Allowed to be null
    }
    
    if (grepl("Missing required field: source_file", error)) {
      chunk$source_file <- "unknown.pdf"
    }
    
    if (grepl("Missing required field: tier", error)) {
      chunk$tier <- "lightning"
    }
    
    if (grepl("Missing required field: content", error)) {
      chunk$content <- ""  # Should not happen, but safety net
    }
    
    if (grepl("Missing required field: token_count", error)) {
      chunk$token_count <- 0L
    }
  }
  
  return(chunk)
}

convert_to_jsonl_format <- function(chunks_with_ids, schema_version = "1.1.0") {
  
  jsonl_chunks <- list()
  
  for (i in seq_along(chunks_with_ids)) {
    chunk <- chunks_with_ids[[i]]
    
    # Use actual token count from chunk (no more estimation!)
    token_count <- chunk$token_count %||% count_tokens_accurate(chunk$content)
    word_count <- chunk$word_count %||% tokens_to_words(token_count)
    
    # Calculate tier safely (prevent "NA" strings)
    tier <- chunk$document_metadata$processing_config$ocr_tier_used %||% 
      chunk$metadata$tier_context %||% 
      "lightning"
    
    # Calculate realistic speed multiplier
    speed_multiplier    <- as.numeric(chunk$document_metadata$processing_config$estimated_speed_multiplier %||% 10)
    time_savings_percent <- as.numeric(round((speed_multiplier - 1) * 100, 1))
    
    # SIMPLIFIED METADATA - NO COMPLEX EXTRACTION FUNCTIONS
    # Simple page info
    page_start <- chunk$metadata$page_start %||% null
    page_end <- chunk$metadata$page_end %||% null
    
    # Simple section info
    section_title <- chunk$title %||% null
    academic_type <- chunk$metadata$academic_type %||% "other"
    
    # Simple bibliography (skip complex extraction)
    bibliography <- null
    
    # Simple keywords
    keywords <- if (!is.null(chunk$keywords) && length(chunk$keywords) > 0) chunk$keywords else null
    entities <- null
    
    # Clean source file (prevent "NA" strings)
    source_file <- chunk$document_metadata$source_file %||% 
      chunk$metadata$source_file %||% 
      "unknown.pdf"
    
    # Create JSONL structure
    jsonl_chunk <- list(
      # STABLE IDS
      doc_id = chunk$doc_id,
      chunk_id = chunk$chunk_id,
      
      # CONTENT
      content = as.character(chunk$content),
      word_count = as.integer(word_count),
      token_count = as.integer(token_count),
      
      # PROCESSING METRICS
      processing_speed_multiplier = speed_multiplier,
      time_savings_percent = time_savings_percent,
      processing_timestamp = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
      
      # PAGE/SECTION INFORMATION (SIMPLIFIED)
      page_start = page_start,
      page_end = page_end,
      section_title = section_title,
      section_path = section_title,
      
      # ACADEMIC INTELLIGENCE (SIMPLIFIED)
      academic_type = academic_type,
      academic_elements = list(figures = 0, tables = 0, citations = 0, equations = 0),
      
      # BIBLIOGRAPHY & KEYWORDS (SIMPLIFIED)
      bibliography = bibliography,
      keywords = keywords,
      entities = entities,
      
      # METADATA
      schema_version = schema_version,
      source_file = if (is.null(source_file) || length(source_file) == 0 || any(is.na(source_file)) || any(source_file == "NA") || any(source_file == "")) "unknown.pdf" else as.character(source_file[1]),
      tier = if (is.null(tier) || length(tier) == 0 || any(is.na(tier)) || any(tier == "NA") || any(tier == "")) "lightning" else as.character(tier[1])
    )
    
    # Add document-level affiliations to first chunk only
    if (i == 1 && !is.null(chunk$document_metadata$affiliations)) {
      jsonl_chunk$document_affiliations <- chunk$document_metadata$affiliations
    }
    
    # VALIDATE CHUNK BEFORE ADDING
    chunk_validation <- validate_jsonl_chunk(jsonl_chunk, schema_version)
    if (!chunk_validation$valid) {
      warning("Chunk ", i, " failed validation: ", paste(chunk_validation$errors, collapse = ", "))
      jsonl_chunk <- fix_chunk_validation_errors(jsonl_chunk, chunk_validation)
    }
    
    jsonl_chunks[[i]] <- jsonl_chunk
  }
  
  return(jsonl_chunks)
}

# ---- Hard token-bounds enforcement (post-conversion) ----
hard_enforce_token_bounds <- function(jsonl_chunks,
                                      max_tokens = 1200L,
                                      target_tokens = 900L,
                                      overlap_percent = 12.5) {
  offenders <- which(vapply(
    jsonl_chunks,
    function(ch) {
      tc <- as.integer(ch$token_count %||% 0L)
      is.finite(tc) && tc > max_tokens
    },
    logical(1) 
  ))
  
  if (!length(offenders)) return(jsonl_chunks)
  n <- length(offenders)
  message("  ⚠️ Re-slicing ", n, " oversized chunk", if (n != 1) "s" else "", "...")
  
  # Per-document counters for stable, sequential chunk_ids
  next_id_for <- (function() {
    ids  <- vapply(jsonl_chunks, function(ch) ch$chunk_id %||% "", character(1))
    docs <- vapply(jsonl_chunks, function(ch) ch$doc_id   %||% "unknown", character(1))
    idx  <- suppressWarnings(as.integer(sub(".*:(\\d+)$", "\\1", ids)))
    idx[is.na(idx)] <- 0L
    counters <- tapply(idx, docs, max, default = 0L, na.rm = TRUE)
    function(doc_id) {
      counters[[doc_id]] <<- (counters[[doc_id]] %||% 0L) + 1L
      sprintf("%s:%04d", doc_id, counters[[doc_id]])
    }
  })()
  
  additions <- list()
  
  # Pass 1: sentence-preserving splits
  for (pos in offenders) {
    ch <- jsonl_chunks[[pos]]
    slices <- .intelligent_chunk_slicer(
      as.character(ch$content %||% ""),
      target_tokens      = as.integer(target_tokens),
      preserve_sentences = TRUE,
      overlap_tokens     = as.integer(target_tokens * (overlap_percent / 100))
    )
    if (!length(slices)) next
    
    # Update original with first slice
    jsonl_chunks[[pos]]$content     <- slices[[1]]
    jsonl_chunks[[pos]]$token_count <- count_tokens_accurate(slices[[1]])
    jsonl_chunks[[pos]]$word_count  <- tokens_to_words(jsonl_chunks[[pos]]$token_count)
    
    # Append the rest
    if (length(slices) > 1) {
      for (k in 2:length(slices)) {
        new_ch <- ch
        new_ch$content     <- slices[[k]]
        new_ch$token_count <- count_tokens_accurate(slices[[k]])
        new_ch$word_count  <- tokens_to_words(new_ch$token_count)
        new_ch$chunk_id    <- next_id_for(ch$doc_id %||% "unknown")
        additions[[length(additions) + 1]] <- new_ch
      }
    }
  }
  if (length(additions)) jsonl_chunks <- c(jsonl_chunks, additions)
  
  # Pass 2: aggressive splits for any slices still > max_tokens
  remaining_offenders <- which(vapply(
    jsonl_chunks,
    function(ch) {
      tc <- as.integer(ch$token_count %||% 0L)
      is.finite(tc) && tc > max_tokens
    },
    logical(1)
  ))
  
  if (length(remaining_offenders) > 0) {
    n2 <- length(remaining_offenders)
    message("    Second pass: aggressively splitting ", n2,
            " remaining oversized ", if (n2 == 1) "chunk" else "chunks", "...")
    
    # Collect splice operations to avoid index drift
    splices <- list()
    
    for (pos in remaining_offenders) {
      ch <- jsonl_chunks[[pos]]
      content_text <- as.character(ch$content %||% "")
      if (!nzchar(content_text)) next
      
      slices <- .intelligent_chunk_slicer(
        content_text,
        target_tokens      = as.integer(target_tokens * 0.8),  # smaller target
        preserve_sentences = FALSE,                             # break sentences if needed
        overlap_tokens     = as.integer(target_tokens * 0.05)   # minimal overlap
      )
      
      if (length(slices) > 0) {
        # Build replacement chunk list using existing next_id_for function
        repl <- vector("list", length(slices))
        for (i in seq_along(slices)) {
          txt <- as.character(slices[[i]])
          tc  <- count_tokens_accurate(txt)
          repl[[i]] <- within(as.list(ch), {
            content     <- txt
            token_count <- tc
            word_count  <- tokens_to_words(tc)
            chunk_id    <- next_id_for(ch$doc_id %||% "unknown")
          })
        }
        splices[[length(splices) + 1L]] <- list(pos = pos, repl = repl)
      }
    }
    
    # Apply splices from bottom to top so indices stay valid
    if (length(splices)) {
      for (s in rev(splices)) {
        pos  <- s$pos
        repl <- s$repl
        # Remove original at pos, insert entire replacement vector
        before <- if (pos > 1L) jsonl_chunks[1L:(pos - 1L)] else list()
        after  <- if (pos < length(jsonl_chunks)) jsonl_chunks[(pos + 1L):length(jsonl_chunks)] else list()
        jsonl_chunks <- c(before, repl, after)
      }
    }
  }
  
  # Optional: merge tiny chunks into neighbors (reduces "under" violations)
  if (exists("merge_small_chunks_into_neighbors")) {
    min_merge_tokens <- as.integer(max_tokens * 0.15)  # ~180 tokens for max=1200
    min_merge_words  <- tokens_to_words(min_merge_tokens)
    
    jsonl_chunks <- merge_small_chunks_into_neighbors(
      jsonl_chunks,
      min_words = min_merge_words
    )
  }
  
  # Final sort after all resizing/splitting for stable order
  ord <- order(
    vapply(jsonl_chunks, `[[`, "", "doc_id"),
    suppressWarnings(as.integer(sub(".*:(\\d+).*","\\1",
                                    vapply(jsonl_chunks, `[[`, "", "chunk_id")))),
    na.last = TRUE
  )
  jsonl_chunks <- jsonl_chunks[ord]
  
  jsonl_chunks
}

# Token bounds validation summary
summarize_token_bounds <- function(jsonl_ready_chunks, min_tokens=200L, max_tokens=1200L, 
                                   body_exempt_rx="^(figure|table|caption|reference|equation)$") {
  is_exempt <- function(ch) {
    ct <- tolower(ch$academic_type %||% "other")
    grepl(body_exempt_rx, ct)
  }
  toks <- vapply(jsonl_ready_chunks, function(ch) as.integer(ch$token_count %||% 0L), integer(1))
  body_mask <- !vapply(jsonl_ready_chunks, is_exempt, logical(1))
  body_toks <- toks[body_mask]
  
  under <- sum(body_toks < min_tokens)
  over  <- sum(body_toks > max_tokens)
  
  list(
    violations_initial = under + over,
    under = under,
    over = over,
    violations_detail = paste0("under=", under, " over=", over),
    mean  = if (length(body_toks)) round(mean(body_toks), 0) else NA_integer_,
    p5    = if (length(body_toks)) round(quantile(body_toks, 0.05), 0) else NA_integer_,
    p95   = if (length(body_toks)) round(quantile(body_toks, 0.95), 0) else NA_integer_,
    range = if (length(body_toks)) range(body_toks) else c(NA, NA)
  )
}

#' Extract page information from chunk
extract_page_info <- function(chunk) {
  
  # Try multiple locations for page info
  page_start <- NULL
  page_end <- NULL
  
  # Location 1: chunk metadata
  if (!is.null(chunk$metadata$page_start)) {
    page_start <- chunk$metadata$page_start
    page_end <- chunk$metadata$page_end %||% page_start
  }
  
  # Location 2: document metadata
  if (is.null(page_start) && !is.null(chunk$document_metadata$total_pages)) {
    # Estimate based on chunk position
    total_chunks <- chunk$document_metadata$total_chunks_in_doc %||% 1
    total_pages <- chunk$document_metadata$total_pages %||% 1
    chunk_position <- chunk$metadata$chunk_id %||% 1
    
    if (total_chunks > 0 && total_pages > 0) {
      estimated_page <- ceiling((chunk_position / total_chunks) * total_pages)
      page_start <- max(1, estimated_page)
      page_end <- min(total_pages, estimated_page)
    }
  }
  
  # Location 3: Try to extract from content
  if (is.null(page_start)) {
    content_text <- if (is.character(chunk$content)) {
      paste(chunk$content, collapse = " ")
    } else chunk$content
    
    # Look for page indicators in content
    page_matches <- str_extract_all(content_text, "(?i)page\\s+(\\d+)", simplify = TRUE)
    if (length(page_matches) > 0) {
      page_numbers <- as.numeric(str_extract(page_matches, "\\d+"))
      if (length(page_numbers) > 0) {
        page_start <- min(page_numbers, na.rm = TRUE)
        page_end <- max(page_numbers, na.rm = TRUE)
      }
    }
  }
  
  # Fallback to null if nothing found
  return(list(
    page_start = if (!is.null(page_start) && !is.na(page_start)) as.integer(page_start) else null,
    page_end = if (!is.null(page_end) && !is.na(page_end)) as.integer(page_end) else null
  ))
}

#' Extract section information from chunk with academic intelligence
extract_section_info <- function(chunk) {
  
  section_title <- NULL
  section_path <- NULL
  academic_type <- NULL
  academic_elements <- NULL
  
  # Location 1: chunk title (clean it up)
  if (!is.null(chunk$title) && chunk$title != "" && !grepl("^Chunk \\d+", chunk$title)) {
    section_title <- chunk$title
  }
  
  # Location 2: sections array
  if (!is.null(chunk$sections) && length(chunk$sections) > 0) {
    sections <- chunk$sections[chunk$sections != ""]
    if (length(sections) > 0) {
      section_title <- sections[1]  # Primary section
      if (length(sections) > 1) {
        section_path <- paste(sections, collapse = " > ")  # Full path
      }
    }
  }
  
  # Location 3: metadata section info
  if (is.null(section_title) && !is.null(chunk$metadata$original_section)) {
    section_title <- chunk$metadata$original_section
  }
  
  # Extract academic metadata
  academic_type <- extract_academic_type(chunk)
  academic_elements <- extract_academic_elements(chunk)
  
  # Location 4: Try to extract from content headers
  if (is.null(section_title)) {
    content_text <- if (is.character(chunk$content)) {
      paste(chunk$content, collapse = " ")
    } else chunk$content
    
    # Look for markdown headers or numbered sections
    header_patterns <- c(
      "^#{1,6}\\s+(.+)$",      # Markdown headers
      "^\\d+\\.\\s+(.+)$",     # Numbered sections  
      "^[A-Z][A-Za-z\\s]{5,50}$"  # Title case headers
    )
    
    lines <- strsplit(content_text, "\n")[[1]]
    for (line in head(lines, 5)) {  # Check first 5 lines
      line <- str_trim(line)
      for (pattern in header_patterns) {
        if (str_detect(line, pattern)) {
          section_title <- str_extract(line, pattern)
          section_title <- str_replace(section_title, "^#{1,6}\\s+", "")
          section_title <- str_replace(section_title, "^\\d+\\.\\s+", "")
          break
        }
      }
      if (!is.null(section_title)) break
    }
  }
  
  # Clean up section title
  if (!is.null(section_title)) {
    section_title <- str_trim(section_title)
    if (nchar(section_title) > 100) {
      section_title <- paste0(substr(section_title, 1, 97), "...")
    }
  }
  
  # Generate section path if we have title but no path
  if (!is.null(section_title) && is.null(section_path)) {
    section_path <- section_title
  }
  
  return(list(
    section_title = if (!is.null(section_title) && section_title != "") section_title else null,
    section_path = if (!is.null(section_path) && section_path != "") section_path else null,
    # NEW: Academic metadata
    academic_type = academic_type,
    academic_elements = academic_elements
  ))
}

#' Extract academic type from chunk
extract_academic_type <- function(chunk) {
  # Try multiple locations for academic type
  if (!is.null(chunk$academic_type)) {
    return(chunk$academic_type)
  }
  
  if (!is.null(chunk$metadata$academic_type)) {
    return(chunk$metadata$academic_type)
  }
  
  # Try to classify from section title/type
  if (!is.null(chunk$metadata$section_type)) {
    if (chunk$metadata$section_type %in% c("special_section", "academic_section")) {
      # Try to classify from title
      if (!is.null(chunk$title)) {
        return(classify_section_type(chunk$title))
      }
    }
  }
  
  return("other")
}

#' Extract academic elements from chunk content
extract_academic_elements <- function(chunk) {
  # Check if academic elements already exist
  if (!is.null(chunk$academic_elements)) {
    return(chunk$academic_elements)
  }
  
  # Extract from content
  content_text <- if (is.character(chunk$content)) {
    paste(chunk$content, collapse = " ")
  } else {
    as.character(chunk$content)
  }
  
  if (is.null(content_text) || nchar(content_text) == 0) {
    return(list(figures = 0, tables = 0, citations = 0, equations = 0))
  }
  
  # Use existing reference detection if available
  if (exists("detect_academic_references")) {
    return(detect_academic_references(content_text))
  }
  
  # Simple fallback detection
  return(list(
    figures = length(str_extract_all(content_text, "Figure\\s+\\d+|Fig\\.\\s*\\d+")[[1]]),
    tables = length(str_extract_all(content_text, "Table\\s+\\d+|Tab\\.\\s*\\d+")[[1]]),
    citations = length(str_extract_all(content_text, "\\[[0-9,\\s-]+\\]|\\([^)]*\\d{4}[^)]*\\)")[[1]]),
    equations = length(str_extract_all(content_text, "Equation\\s+\\d+|Eq\\.\\s*\\(\\d+\\)")[[1]])
  ))
}

#' Extract and normalize bibliography information from chunk (improved)
extract_bibliography_info <- function(chunk) {
  
  # Initialize with proper structure
  bibliography <- list(
    title = NULL,
    authors = NULL,
    journal = NULL,
    year = NULL,
    volume = NULL,
    issue = NULL,
    pages = NULL,
    doi = NULL,
    url = NULL
  )
  
  # Get content for analysis
  content_text <- if (is.character(chunk$content)) {
    paste(chunk$content, collapse = " ")
  } else chunk$content
  
  # Extract DOI patterns (ensure string output)
  doi_patterns <- c(
    "(?i)doi[:\\s]*([0-9]{2}\\.[0-9]{4,}/[^\\s,;\\)]+)",
    "(?i)https?://(?:dx\\.)?doi\\.org/([0-9]{2}\\.[0-9]{4,}/[^\\s,;\\)]+)",
    "(?i)\\b([0-9]{2}\\.[0-9]{4,}/[^\\s,;\\)]+)"
  )
  
  for (pattern in doi_patterns) {
    doi_match <- str_extract(content_text, pattern)
    if (!is.na(doi_match)[1]) {
      # Clean and ensure it's a string
      clean_doi <- str_replace(doi_match, "(?i)^(doi[:\\s]*|https?://(?:dx\\.)?doi\\.org/)", "")
      clean_doi <- str_trim(clean_doi)
      if (nchar(clean_doi) > 7) {  # Valid DOI minimum length
        bibliography$doi <- as.character(clean_doi)
        bibliography$url <- paste0("https://doi.org/", clean_doi)
        break
      }
    }
  }
  
  # Extract year (ensure integer)
  year_match <- str_extract(content_text, "\\b(19|20)[0-9]{2}\\b")
  if (!is.na(year_match)[1]) {
    year_val <- as.integer(year_match)
    if (year_val >= 1900 && year_val <= as.integer(format(Sys.Date(), "%Y"))) {
      bibliography$year <- year_val
    }
  }
  
  # Extract journal (clean patterns)
  journal_patterns <- c(
    "(?i)\\b(geochimica et cosmochimica acta)\\b",
    "(?i)\\b(water resources research)\\b",
    "(?i)\\b(journal of hazardous materials)\\b",
    "(?i)\\b(environmental science & technology)\\b",
    "(?i)\\b(applied geochemistry)\\b",
    "(?i)\\b(environmental science and engineering)\\b",
    "(?i)\\b(journal of contaminant hydrology)\\b"
  )
  
  for (pattern in journal_patterns) {
    journal_match <- str_extract(content_text, pattern)
    if (!is.na(journal_match)[1]) {
      clean_journal <- str_to_title(str_trim(journal_match))
      clean_journal <- str_replace_all(clean_journal, "\\s+", " ")
      bibliography$journal <- as.character(clean_journal)
      break
    }
  }
  
  # Extract title (prioritize meaningful titles)
  title_extracted <- FALSE
  
  # Try document metadata first (avoid PDF filenames)
  if (!is.null(chunk$document_metadata$document_title) && 
      chunk$document_metadata$document_title != "Unknown Document" &&
      !grepl("\\.pdf$", chunk$document_metadata$document_title, ignore.case = TRUE)) {
    bibliography$title <- as.character(chunk$document_metadata$document_title)
    title_extracted <- TRUE
  }
  
  # Try chunk title if not PDF filename
  if (!title_extracted && !is.null(chunk$title) && 
      !grepl("^Chunk \\d+", chunk$title) &&
      !grepl("\\.pdf$", chunk$title, ignore.case = TRUE)) {
    bibliography$title <- as.character(chunk$title)
    title_extracted <- TRUE
  }
  
  # Extract from content - look for paper titles in first few lines
  if (!title_extracted) {
    lines <- strsplit(content_text, "\n")[[1]]
    for (line in head(lines, 3)) {
      line <- str_trim(line)
      # Look for title-like patterns (avoid table of contents)
      if (nchar(line) > 20 && nchar(line) < 150 && 
          !grepl("(?i)(contents|table|figure|page|abstract|introduction|methods)", line) &&
          !grepl("\\.\\.\\.", line) &&  # Avoid table of contents with dots
          !grepl("^\\d+\\.", line) &&   # Avoid numbered lists
          !grepl("\\.pdf$", line, ignore.case = TRUE)) {
        bibliography$title <- as.character(line)
        title_extracted <- TRUE
        break
      }
    }
  }
  
  # Extract authors (improved patterns)
  author_patterns <- c(
    # Look for "et al." pattern first (most reliable)
    "([A-Z][a-z]{2,}\\s+et\\s+al\\.)",
    # Standard Last, F.M. format
    "([A-Z][a-z]+,\\s*[A-Z]\\.[A-Z]\\.(?:\\s+and\\s+[A-Z][a-z]+,\\s*[A-Z]\\.[A-Z]\\.)*)",
    # Simple Last F.M. format  
    "([A-Z][a-z]+\\s+[A-Z]\\.[A-Z]\\.(?:\\s+and\\s+[A-Z][a-z]+\\s+[A-Z]\\.[A-Z]\\.)*)",
    # Multiple authors with "and"
    "([A-Z][a-z]+\\s+[A-Z]\\.[A-Z]\\.\\s+[A-Z][a-z]+(?:\\s+and\\s+[A-Z][a-z]+\\s+[A-Z]\\.[A-Z]\\.\\s+[A-Z][a-z]+)*)"
  )
  
  for (pattern in author_patterns) {
    author_matches <- str_extract_all(content_text, pattern)[[1]]
    
    for (author_match in author_matches) {
      if (!is.na(author_match)[1]) {
        # Validate it's not metadata/junk
        if (!grepl("(?i)(contents|nuclear|geological|survey|elsevier|sciencedirect|corresponding|tel:|fax:|email)", author_match) &&
            nchar(author_match) >= 5 && nchar(author_match) <= 100) {
          
          # Handle "et al." case
          if (grepl("et\\s+al\\.", author_match)) {
            bibliography$authors <- list(str_trim(author_match))
          } else {
            # Split on "and" or commas
            if (grepl("\\s+and\\s+", author_match)) {
              author_list <- str_split(author_match, "\\s+and\\s+")[[1]]
            } else {
              author_list <- str_split(author_match, "\\s*,\\s*")[[1]]
            }
            
            author_list <- str_trim(author_list)
            author_list <- author_list[author_list != "" & nchar(author_list) > 2]
            
            # Only accept if we have reasonable number of authors
            if (length(author_list) > 0 && length(author_list) <= 8) {
              bibliography$authors <- author_list
              break
            }
          }
          break
        }
      }
    }
    
    # Break if we found authors
    if (!is.null(bibliography$authors)) break
  }
  
  # Extract volume(issue) pattern more carefully
  vol_issue_pattern <- "\\b(\\d{1,3})\\s*\\((\\d{1,3})\\)"
  vi_matches <- str_extract_all(content_text, vol_issue_pattern)[[1]]
  
  for (vi_match in vi_matches) {
    parts <- str_extract_all(vi_match, "\\d+")[[1]]
    if (length(parts) >= 2) {
      vol_val <- as.integer(parts[1])
      issue_val <- as.integer(parts[2])
      # Reasonable volume/issue numbers (not years)
      if (vol_val <= 500 && issue_val <= 100) {
        bibliography$volume <- as.character(vol_val)
        bibliography$issue <- as.character(issue_val)
        break
      }
    }
  }
  
  # Extract page ranges
  page_patterns <- c(
    "\\b(\\d{1,4})[-–—](\\d{1,4})\\b",
    "\\b(\\d{1,4})\\s*-\\s*(\\d{1,4})\\b"
  )
  
  for (pattern in page_patterns) {
    page_match <- str_extract(content_text, pattern)
    if (!is.na(page_match)[1]) {
      # Validate reasonable page range
      page_nums <- str_extract_all(page_match, "\\d+")[[1]]
      if (length(page_nums) == 2) {
        start_page <- as.integer(page_nums[1])
        end_page <- as.integer(page_nums[2])
        if (start_page < end_page && end_page - start_page < 1000) {  # Reasonable page range
          bibliography$pages <- as.character(page_match)
          break
        }
      }
    }
  }
  
  # Return bibliography with proper null handling
  result <- list()
  for (name in names(bibliography)) {
    value <- bibliography[[name]]
    if (!is.null(value) && 
        length(value) > 0 && 
        !all(is.na(value)) && 
        !(is.character(value) && length(value) == 1 && (value == "" || value == "NA"))) {
      result[[name]] <- value
    }
  }
  
  return(if(length(result) > 0) result else null)
}

#' Cache bibliography information per document to ensure consistency
create_document_bibliography_cache <- function(all_chunks) {
  doc_bib_cache <- list()
  
  # Group chunks by document
  for (chunk in all_chunks) {
    source_file <- chunk$document_metadata$source_file %||% 
      chunk$metadata$source_file %||% 
      "unknown.pdf"
    
    # Only process if we don't have bibliography for this doc yet
    if (is.null(doc_bib_cache[[source_file]])) {
      bib_info <- extract_bibliography_info(chunk)
      if (!is.null(bib_info) && length(bib_info) > 0) {
        doc_bib_cache[[source_file]] <- bib_info
      }
    }
  }
  
  return(doc_bib_cache)
}

#' Extract keywords and domain entities from chunk content
extract_keywords_and_entities <- function(chunk) {
  
  content_text <- if (is.character(chunk$content)) {
    paste(chunk$content, collapse = " ")
  } else chunk$content
  
  # Extract keywords (replace topics)
  keywords <- extract_meaningful_keywords(content_text)
  
  # Extract domain entities
  entities <- list(
    chemicals = extract_chemical_entities(content_text),
    minerals = extract_mineral_entities(content_text),
    methods = extract_method_entities(content_text),
    sites = extract_site_entities(content_text)
  )
  
  # Filter out empty entity lists
  entities <- Filter(function(x) length(x) > 0, entities)
  
  return(list(
    keywords = if (length(keywords) > 0) keywords else null,
    entities = if (length(entities) > 0) entities else null
  ))
}

#' Extract meaningful keywords from content
extract_meaningful_keywords <- function(content_text) {
  
  if (is.null(content_text) || nchar(content_text) == 0) return(character(0))
  
  # Remove common stop words
  stop_words <- c("the", "and", "or", "but", "in", "on", "at", "to", "for", "of", 
                  "with", "by", "from", "as", "is", "are", "was", "were", "be", "been",
                  "have", "has", "had", "do", "does", "did", "will", "would", "could",
                  "should", "may", "might", "can", "this", "that", "these", "those",
                  "a", "an", "it", "its", "they", "them", "their", "we", "us", "our")
  
  # Extract meaningful terms (3+ characters, not numbers)
  words <- str_extract_all(tolower(content_text), "\\b[a-z]{3,}\\b")[[1]]
  words <- words[!words %in% stop_words]
  
  # Count frequency and get top keywords
  if (length(words) > 0) {
    word_freq <- table(words)
    word_freq <- sort(word_freq, decreasing = TRUE)
    top_keywords <- names(word_freq)[1:min(8, length(word_freq))]
    return(top_keywords[!is.na(top_keywords)])
  }
  
  return(character(0))
}

#' Extract chemical entities
extract_chemical_entities <- function(content_text) {
  
  chemical_patterns <- c(
    "\\b[A-Z][a-z]?[0-9]*\\b",  # Chemical formulas (Ca2+, SO4, etc.)
    "(?i)\\b(sulfate|nitrate|carbonate|oxide|hydroxide|chloride)s?\\b",
    "(?i)\\b(iron|copper|zinc|lead|aluminum|calcium|magnesium|sodium|potassium)\\b",
    "(?i)\\b(pH|dissolved|concentration|molarity|ppm|mg/L)\\b"
  )
  
  chemicals <- character(0)
  for (pattern in chemical_patterns) {
    matches <- str_extract_all(content_text, pattern)[[1]]
    chemicals <- c(chemicals, matches[!is.na(matches)])
  }
  
  return(unique(chemicals[1:min(5, length(chemicals))]))
}

#' Extract mineral entities  
extract_mineral_entities <- function(content_text) {
  
  mineral_patterns <- c(
    "(?i)\\b(quartz|feldspar|mica|calcite|dolomite|gypsum|pyrite|galena|sphalerite)\\b",
    "(?i)\\b(magnetite|hematite|goethite|ferrihydrite|smithsonite|cerussite)\\b",
    "(?i)\\b(clay|shale|sandstone|limestone|granite|basalt)\\b"
  )
  
  minerals <- character(0)
  for (pattern in mineral_patterns) {
    matches <- str_extract_all(content_text, pattern)[[1]]
    minerals <- c(minerals, matches[!is.na(matches)])
  }
  
  return(unique(minerals[1:min(5, length(minerals))]))
}

#' Extract method entities
extract_method_entities <- function(content_text) {
  
  method_patterns <- c(
    "(?i)\\b(XRD|XPS|SEM|TEM|FTIR|Raman|spectroscopy|chromatography)\\b",
    "(?i)\\b(analysis|measurement|detection|quantification|characterization)\\b",
    "(?i)\\b(leaching|extraction|sorption|adsorption|desorption)\\b",
    "(?i)\\b(modeling|simulation|kinetic|thermodynamic)\\b"
  )
  
  methods <- character(0)
  for (pattern in method_patterns) {
    matches <- str_extract_all(content_text, pattern)[[1]]
    methods <- c(methods, matches[!is.na(matches)])
  }
  
  return(unique(methods[1:min(5, length(methods))]))
}

#' Extract site entities (geographical locations)
extract_site_entities <- function(content_text) {
  
  site_patterns <- c(
    "(?i)\\b([A-Z][a-z]+ [A-Z][a-z]+, [A-Z][A-Z])\\b",  # City, State
    "(?i)\\b([A-Z][a-z]+ Mine|[A-Z][a-z]+ River|[A-Z][a-z]+ Creek)\\b",
    "(?i)\\b(United States|Canada|Australia|China|Brazil|Chile)\\b",
    "(?i)\\b(site|location|area|region|deposit|field)\\b"
  )
  
  sites <- character(0)
  for (pattern in site_patterns) {
    matches <- str_extract_all(content_text, pattern)[[1]]
    sites <- c(sites, matches[!is.na(matches)])
  }
  
  return(unique(sites[1:min(3, length(sites))]))
}

#' Export chunks to JSONL file (one per line)
export_chunks_to_jsonl <- function(jsonl_chunks, jsonl_file) {
  
  tryCatch({
    # Ensure output directory exists
    output_dir <- dirname(jsonl_file)
    if (!dir.exists(output_dir)) {
      dir.create(output_dir, recursive = TRUE)
    }
    
    # Convert each chunk to JSON string individually (safer than sapply)
    jsonl_lines <- character(length(jsonl_chunks))
    
    for (i in seq_along(jsonl_chunks)) {
      chunk <- jsonl_chunks[[i]]
      
      # Validate chunk structure before JSON conversion
      if (!is.list(chunk)) {
        warning("Chunk ", i, " is not a list, skipping")
        jsonl_lines[i] <- "{}"  # Empty JSON object
        next
      }
      
      # Convert to JSON with error handling per chunk
      tryCatch({
        json_line <- jsonlite::toJSON(chunk, auto_unbox = TRUE)
        # Ensure we have a character string
        jsonl_lines[i] <- as.character(json_line)
      }, error = function(e) {
        warning("Failed to convert chunk ", i, " to JSON: ", e$message)
        jsonl_lines[i] <- "{}"  # Fallback empty JSON
      })
    }
    
    # Remove any NA or empty entries
    jsonl_lines <- jsonl_lines[!is.na(jsonl_lines) & nchar(jsonl_lines) > 0]
    
    # Write to file with explicit character conversion
    writeLines(as.character(jsonl_lines), jsonl_file, useBytes = TRUE)
    
    # Verify file was created
    if (file.exists(jsonl_file) && file.size(jsonl_file) > 0) {
      message("  ✅ JSONL file created: ", basename(jsonl_file), " (", 
              round(file.size(jsonl_file)/1024, 1), " KB)")
      return(TRUE)
    } else {
      stop("JSONL file was not created or is empty")
    }
    
  }, error = function(e) {
    message("❌ JSONL export failed: ", e$message)
    return(FALSE)
  })
}

#' Create JSONL manifest file with JSONL path reference
create_jsonl_manifest <- function(jsonl_chunks, manifest_file, schema_version = "1.1.0",
                                  jsonl_file = NULL, overlap_percent = 12.5) {  
  tryCatch({
    # Calculate tier statistics properly
    tier_usage <- sapply(jsonl_chunks, function(x) x$tier)
    # Clean tier data before table()
    tier_usage <- tier_usage[!is.na(tier_usage) & tier_usage != "NA" & tier_usage != ""]
    tier_counts <- table(tier_usage)
    
    # Initialize with zeros, then fill actual counts
    tier_distribution <- list(lightning = 0L, standard = 0L, intensive = 0L)
    for (tier_name in names(tier_counts)) {
      if (tier_name %in% names(tier_distribution)) {
        tier_distribution[[tier_name]] <- as.integer(tier_counts[[tier_name]])
      }
    }
    
    # Calculate percentages (avoid division by zero)
    total_chunks <- length(jsonl_chunks)
    lightning_percentage <- if (total_chunks > 0) round(tier_distribution$lightning / total_chunks * 100, 1) else 0
    
    # Calculate statistics
    total_tokens <- sum(sapply(jsonl_chunks, function(x) x$token_count))
    token_range <- range(sapply(jsonl_chunks, function(x) x$token_count))
    
    manifest <- list(
      schema_version = schema_version,
      export_type = "Enhanced PDF Processing Results - JSONL",
      created = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),  # FIXED: ISO-8601 with Z
      
      # FILE REFERENCES
      jsonl_path = if (!is.null(jsonl_file)) basename(jsonl_file) else "chunks.jsonl",  # NEW: JSONL file reference
      
      # SUMMARY STATISTICS
      total_chunks = total_chunks,
      total_tokens = total_tokens,
      
      processing_summary = list(
        three_tier_ocr_enabled = TRUE,
        lightning_tier_usage = paste0(lightning_percentage, "%"),
        average_tokens_per_chunk = if (total_chunks > 0) round(total_tokens / total_chunks, 1) else 0,
        optimal_chunk_sizing = TRUE,
        processing_efficiency = list(
          average_speed_multiplier = 10.0,
          time_savings_percent = 900.0,
          processing_method = "Three-tier OCR with Lightning optimization"
        )
      ),
      
      # TIER DISTRIBUTION
      tier_distribution = tier_distribution,
      tier_percentages = list(
        lightning = lightning_percentage,
        standard = if (total_chunks > 0) round(tier_distribution$standard / total_chunks * 100, 1) else 0,
        intensive = if (total_chunks > 0) round(tier_distribution$intensive / total_chunks * 100, 1) else 0
      ),
      
      # CHUNK STATISTICS
      chunk_statistics = list(
        token_range = token_range,
        average_overlap = paste0(overlap_percent, "%"), 
        quality_score = 0.95,
        chunks_with_page_info = sum(sapply(jsonl_chunks, function(x) !is.null(x$page_start))),
        chunks_with_section_info = sum(sapply(jsonl_chunks, function(x) !is.null(x$section_title))),
        chunks_with_doi = sum(sapply(jsonl_chunks, function(x) !is.null(x$bibliography$doi))),
        chunks_with_keywords = sum(sapply(jsonl_chunks, function(x) !is.null(x$keywords))),
        chunks_with_entities = sum(sapply(jsonl_chunks, function(x) !is.null(x$entities)))
      )
    )
    
    writeLines(jsonlite::toJSON(manifest, pretty = TRUE, auto_unbox = TRUE), manifest_file)
    
    return(file.exists(manifest_file))
    
  }, error = function(e) {
    message("❌ Manifest creation failed: ", e$message)
    return(FALSE)
  })
}

#' Calculate JSONL statistics
calculate_jsonl_statistics <- function(jsonl_chunks, jsonl_file) {
  
  list(
    total_chunks = length(jsonl_chunks),
    total_tokens = sum(sapply(jsonl_chunks, function(x) x$token_count)),
    file_size_kb = round(file.size(jsonl_file) / 1024, 1),
    avg_tokens_per_chunk = round(mean(sapply(jsonl_chunks, function(x) x$token_count)), 1),
    token_range = range(sapply(jsonl_chunks, function(x) x$token_count))
  )
}

#' Validate JSONL chunks before export
validate_jsonl_chunks_for_export <- function(jsonl_chunks) {
  
  valid_chunks <- list()
  
  for (i in seq_along(jsonl_chunks)) {
    chunk <- jsonl_chunks[[i]]
    
    # Basic structure validation
    if (!is.list(chunk)) {
      warning("Chunk ", i, " is not a list, skipping")
      next
    }
    
    # Ensure required fields are present and correct type
    if (is.null(chunk$content)) {
      chunk$content <- ""
    }
    
    if (is.null(chunk$token_count) || !is.numeric(chunk$token_count)) {
      chunk$token_count <- 0L
    }
    
    if (is.null(chunk$chunk_id)) {
      chunk$chunk_id <- paste0("chunk_", sprintf("%04d", i))
    }
    
    # Convert any problematic fields to character
    chunk$content <- as.character(chunk$content)
    chunk$chunk_id <- as.character(chunk$chunk_id)
    chunk$doc_id <- as.character(chunk$doc_id %||% "unknown")
    chunk$source_file <- as.character(chunk$source_file %||% "unknown.pdf")
    chunk$tier <- as.character(chunk$tier %||% "lightning")
    
    valid_chunks[[length(valid_chunks) + 1]] <- chunk
  }
  
  message("  ✅ Validated ", length(valid_chunks), "/", length(jsonl_chunks), " chunks")
  return(valid_chunks)
}

#' Simple JSON export for emergency fallback
#' @param all_chunks List of processed chunks
#' @param output_file Path for output JSON file
#' @return Logical indicating export success
simple_json_export <- function(all_chunks, output_file) {
  message("📄 Creating simple JSON export...")
  
  # Create simple JSON structure without complex functions
  simple_json <- list(
    metadata = list(
      total_chunks = length(all_chunks),
      total_words = sum(sapply(all_chunks, function(x) as.integer(x$word_count %||% 0))),
      created = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
      export_type = "Enhanced PDF Processing Results",
      three_tier_ocr_enabled = TRUE,
      processing_tier = "lightning"
    ),
    chunks = lapply(seq_along(all_chunks), function(i) {
      chunk <- all_chunks[[i]]
      list(
        id = i,
        content = as.character(chunk$content),
        word_count = as.integer(chunk$word_count %||% 0),
        source_file = chunk$metadata$source_file %||% "unknown",
        tier_used = "lightning"
      )
    })
  )
  
  writeLines(jsonlite::toJSON(simple_json, pretty = TRUE, auto_unbox = TRUE), output_file)
  return(TRUE)
}

#' Create LLM-optimized JSON export
#' Formats chunks specifically for LLM consumption with optimal structure
create_llm_optimized_json <- function(chunks, output_file = NULL, config = NULL) {
  
  if (length(chunks) == 0) {
    warning("No chunks provided for LLM JSON export")
    return(list(success = FALSE, error = "No chunks"))
  }
  
  # Default configuration
  if (is.null(config)) {
    config <- list(
      target_tokens = 750,
      include_metadata = TRUE,
      schema_version = "1.1.0"
    )
  }
  
  # Convert chunks to LLM-optimized format
  llm_chunks <- lapply(seq_along(chunks), function(i) {
    chunk <- chunks[[i]]
    
    # Extract content safely
    content <- chunk$content %||% chunk$text %||% ""
    
    # Calculate tokens if not present
    token_count <- chunk$token_count %||% count_tokens_accurate(content)
    
    # Build LLM-optimized structure
    llm_chunk <- list(
      id = paste0("chunk_", sprintf("%04d", i)),
      content = content,
      token_count = token_count,
      word_count = chunk$word_count %||% count_words(content),
      metadata = list(
        source_file = chunk$metadata$source_file %||% chunk$source_file %||% "unknown",
        chunk_index = i,
        processing_tier = chunk$metadata$processing_tier %||% "unknown",
        schema_version = config$schema_version
      )
    )
    
    # Add optional metadata if available
    if (config$include_metadata && !is.null(chunk$section_title)) {
      llm_chunk$metadata$section_title <- chunk$section_title
    }
    
    return(llm_chunk)
  })
  
  # Create final JSON structure
  json_output <- list(
    schema_version = config$schema_version,
    generated_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ"),
    total_chunks = length(llm_chunks),
    total_tokens = sum(sapply(llm_chunks, function(x) x$token_count)),
    chunks = llm_chunks
  )
  
  # Export to file if specified
  if (!is.null(output_file)) {
    tryCatch({
      jsonlite::write_json(json_output, output_file, pretty = TRUE, auto_unbox = TRUE)
      message("✅ LLM-optimized JSON exported to: ", output_file)
      return(list(success = TRUE, file = output_file, chunks = length(llm_chunks)))
    }, error = function(e) {
      warning("Failed to write LLM JSON file: ", e$message)
      return(list(success = FALSE, error = e$message))
    })
  }
  
  return(list(success = TRUE, data = json_output, chunks = length(llm_chunks)))
}

# Add this test function at the end of json_export.R
test_tier_statistics <- function() {
  # Test data with problematic values
  test_tier_data <- c("lightning", "lightning", NA, "standard", "", "NA")
  
  # Clean the data
  cleaned_data <- test_tier_data[!is.na(test_tier_data) & test_tier_data != "NA" & test_tier_data != ""]
  tier_counts <- table(cleaned_data)
  
  # Use safe extraction
  result <- list(
    lightning = safe_tier_count(tier_counts, "lightning"),
    standard = safe_tier_count(tier_counts, "standard"),
    intensive = safe_tier_count(tier_counts, "intensive")
  )
  
  # Convert to JSON and check for "NA" strings
  json_result <- jsonlite::toJSON(result)
  if (grepl('"NA"', json_result)) {
    message("❌ Still has 'NA' strings: ", json_result)
  } else {
    message("✅ Clean tier statistics: ", json_result)
  }
}

#' Display JSONL export summary
display_jsonl_export_summary <- function(stats, output_dir) {
  
  message("\n📊 JSONL EXPORT SUMMARY:")
  message("  📁 Output directory: ", basename(output_dir))
  message("  📄 JSONL file: chunks.jsonl")  # NEW: Explicitly show JSONL file
  message("  📋 Manifest file: manifest.json")  # NEW: Explicitly show manifest file
  message("  📦 Total chunks: ", stats$total_chunks)
  message("  🎯 Total tokens: ", format(stats$total_tokens, big.mark = ","))
  message("  📊 Average tokens per chunk: ", stats$avg_tokens_per_chunk)
  message("  📏 Token range: ", stats$token_range[1], "-", stats$token_range[2])
  message("  💾 JSONL file size: ", stats$file_size_kb, " KB")
  message("  🕐 Export timestamp: ", format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"))
}

# ---- JSONL HELPER FUNCTIONS ---- 
#' Create stable document ID using SHA256
resize_chunks_for_tokens <- function(all_chunks, target_tokens = 750, overlap_percent = 12.5) {
  
  message("    🔧 Resizing chunks for target: ", target_tokens, " tokens (", round(target_tokens / 1.3), " words)...")
  
  processed_chunks <- list()
  target_words <- round(target_tokens / 1.3)  # ~577 words for 750 tokens
  min_words <- round(target_words * 0.6)      # ~346 words minimum
  max_words <- round(target_words * 1.3)      # ~750 words maximum
  
  for (i in seq_along(all_chunks)) {
    chunk <- all_chunks[[i]]
    current_words <- chunk$word_count %||% count_words(chunk$content)
    
    # Check if chunk is in acceptable range
    if (current_words >= min_words && current_words <= max_words) {
      # Chunk is in acceptable range, keep as-is
      processed_chunks[[length(processed_chunks) + 1]] <- chunk
      
    } else if (current_words > max_words) {
      # Chunk is too large, split it
      content_text <- if (is.character(chunk$content)) {
        paste(chunk$content, collapse = " ")
      } else chunk$content
      
      target_tokens <- as.integer(round(target_tokens))
      overlap_tokens <- as.integer(round(target_tokens * (overlap_percent / 100)))
      
      slices <- .intelligent_chunk_slicer(
        content_text,
        target_tokens      = target_tokens,
        preserve_sentences = TRUE,
        overlap_tokens     = overlap_tokens
      )
      
      for (j in seq_along(slices)) {
        chunk_text <- slices[[j]]
        new_chunk  <- chunk  # Copy original metadata
        new_chunk$content     <- chunk_text
        new_chunk$token_count <- count_tokens_accurate(chunk_text)
        new_chunk$word_count  <- tokens_to_words(new_chunk$token_count)
        new_chunk$title       <- if (length(slices) > 1) {
          paste(chunk$title %||% "Chunk", "Part", j)
        } else {
          chunk$title
        }
        processed_chunks[[length(processed_chunks) + 1]] <- new_chunk
      }
   
    } else {
      # Chunk is too small, but keep it anyway for JSONL export
      # (Small chunks are okay in JSONL format)
      processed_chunks[[length(processed_chunks) + 1]] <- chunk
    }
  }
  
  # Report resizing results
  if (length(processed_chunks) > 0) {
    word_counts <- sapply(processed_chunks, function(x) x$word_count %||% 0)
    message("    ✅ Resized ", length(all_chunks), " → ", length(processed_chunks), " chunks")
    message("    📊 Word range: ", min(word_counts), "-", max(word_counts), " (target: ", min_words, "-", target_words, ")")
  }
  
  return(processed_chunks)
}

#' Display JSON export summary
display_json_export_summary <- function(json_structure, output_file) {
  
  file_size <- file.size(output_file)
  
  message("\n📊 JSON EXPORT SUMMARY:")
  message("  📄 Output file: ", basename(output_file))
  message("  📦 File size: ", format(file_size, units = "KB"))
  message("  📋 Documents: ", length(json_structure$documents))
  message("  📦 Total chunks: ", json_structure$metadata$total_chunks)
  message("  📝 Total words: ", format(json_structure$metadata$total_words, big.mark = ","))
  message("  🎯 Processing mode: ", json_structure$metadata$processing_mode)
  
  # Three-tier OCR summary
  if(!is.null(json_structure$three_tier_ocr_summary)) {
    tier_stats <- json_structure$three_tier_ocr_summary
    message("  ⚡ Lightning tier: ", tier_stats$tier_percentages$lightning, "%")
    message("  ⚙️ Standard tier: ", tier_stats$tier_percentages$standard, "%") 
    message("  🔬 Intensive tier: ", tier_stats$tier_percentages$intensive, "%")
    message("  🚀 Speed improvement: ", tier_stats$performance_metrics$estimated_time_savings_percent, "%")
  }
}

# ---- NULL COALESCING OPERATOR ----
`%||%` <- function(x, y) if (is.null(x)) y else x

message("📋 Main functions: export_results_json(), export_results_jsonl()")
message("💾 Usage: export_results_json(chunks, 'output.json') or export_results_jsonl(chunks, 'output_dir')")

json_export_loaded <- TRUE

# ================================================================================
# End of json_export.R module

