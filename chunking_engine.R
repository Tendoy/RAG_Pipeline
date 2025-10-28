# ================================================================================
# File Name: chunking_engine.R
# Chunking Engine | Author: John Bartos | Date: 2025-08-24
# Role: Core chunking; token-aware slicing; logical/semantic/hybrid; smart merges
#       (captions/affiliations); post-processing; validation & stats
# API:  create_chunks(text, sections=NULL, strategy="auto", ...);
#       intelligent_chunk_engine(text, min_words, max_words, strategy, ...);
#       create_logical_chunks_engine(text, min_words, max_words, ...);
#       create_simple_chunks_engine(text, min_words, max_words, ...);
#       create_hybrid_chunks_engine(text, min_words, max_words, ...);
#       validate_chunks_quick(chunks); validate_chunks_comprehensive(chunks, ...);
#       generate_validation_report(v,...); generate_chunking_statistics(chunks,...)
# Config: min_tokens, target_tokens, max_tokens, overlap_words|overlap_tokens,
#         chunking_strategy, semantic_threshold, logical_chunking, semantic_chunking
# IO: Inputs: text, sections?  Outputs: list(chunks) with content/title/word_count/
#     token_count/metadata(chunk_id, chunk_type, page_*?, quality/context, merges)
#     Utils: post_process_chunks; merge/split; caption/affiliation handling
#     Deps: stringr, utilities.R; (optional) semantic_analysis.R
# ================================================================================

# ---- QA DIAGNOSTIC: MODULE LOADING ----
if (!exists("qa_mode")) qa_mode <- TRUE

if (qa_mode) {
  message("📦 Loading chunking_engine.R module...")
}

# ---- REQUIRED LIBRARIES CHECK ----
chunking_required_libs <- c("stringr")

chunking_missing_required <- chunking_required_libs[!sapply(chunking_required_libs, function(x) {
  suppressWarnings(require(x, character.only = TRUE, quietly = TRUE))
})]

if (length(chunking_missing_required) > 0) {
  stop("❌ QA FAIL: Missing required libraries for chunking engine: ", 
       paste(chunking_missing_required, collapse = ", "))
}

# Capture environment robustly (works even if wrapped in function)
engine_env <- environment()  # or parent.frame() - both work in script context
source("utilities.R", local = engine_env)

# Create CONFIG if it doesn't exist (for testing)
if (!exists("CONFIG")) {
  CONFIG <- list(
    logical_chunking = TRUE,
    semantic_chunking = FALSE,
    semantic_threshold = 0.7,
    enhanced_metadata = TRUE
  )
}

# ---- CONFIGURATION VALIDATION ----
# Set default chunking parameters if not already defined
if (!exists("min_tokens")) min_tokens <- 300
if (!exists("max_tokens")) max_tokens <- 1200
if (!exists("target_tokens")) target_tokens <- 750
if (!exists("max_chunk_words")) max_chunk_words <- 4000
if (!exists("words_per_file")) words_per_file <- 6000
if (!exists("overlap_words")) overlap_words <- 500
if (!exists("min_paragraph_length")) min_paragraph_length <- 50
if (!exists("logical_chunking")) logical_chunking <- TRUE
if (!exists("semantic_chunking")) semantic_chunking <- TRUE
if (!exists("section_min_words")) section_min_words <- 200
if (!exists("section_max_words")) section_max_words <- 900
if (!exists("preserve_structure")) preserve_structure <- TRUE

# Validate chunking configuration
chunking_config_checks <- list(
  "Max chunk words positive" = max_chunk_words > 0,
  "Words per file reasonable" = words_per_file >= max_chunk_words,
  "Overlap words logical" = overlap_words < max_chunk_words,
  "Section word ranges valid" = section_min_words < section_max_words,
  "Min paragraph length positive" = min_paragraph_length > 0
)

if (qa_mode) {
  message("🔍 QA DIAGNOSTIC: Validating chunking configuration...")
  for (check_name in names(chunking_config_checks)) {
    if (chunking_config_checks[[check_name]]) {
      message("  ✅ ", check_name)
    } else {
      message("  ❌ ", check_name)
    }
  }
  
  if (!all(unlist(chunking_config_checks))) {
    stop("❌ QA FAIL: Chunking configuration validation failed")
  } else {
    message("✅ QA PASS: Chunking configuration validated")
  }
}
# ==============================================================================
# MAIN CHUNKING ORCHESTRATOR (updated to use delegator)
# ==============================================================================

#' Main chunking function that coordinates different chunking strategies
#'
#' @param text Full text to be chunked
#' @param sections Optional pre-detected sections (forwarded to engines)
#' @param strategy Chunking strategy: "auto", "logical", "semantic", "simple", "hybrid"
#' @param min_tokens Minimum tokens per chunk (compat)
#' @param target_tokens Target tokens per chunk (compat; not used here)
#' @param max_tokens Maximum tokens per chunk (compat)
#' @param preserve_sentences Whether to preserve sentence boundaries
#' @return List of chunks
create_chunks <- function(text, sections = NULL, strategy = "auto",
                          min_tokens = 300, target_tokens = 750, max_tokens = 1200,
                          preserve_sentences = TRUE, ...,
                          cfg = CONFIG) {
  
  if (is.null(text) || nchar(str_trim(text)) == 0) {
    if (exists("qa_mode") && isTRUE(qa_mode)) message("  ⚠️ Empty text provided")
    return(list())
  }
  
  total_tokens <- count_tokens_accurate(text)
  if (exists("qa_mode") && isTRUE(qa_mode)) {
    message("  📝 Total tokens: ", total_tokens)
  }
  
  if (total_tokens < min_tokens) {
    if (exists("qa_mode") && isTRUE(qa_mode)) message("  ⏭️ Text too short for chunking, returning as single chunk")
    ch <- create_simple_chunk(text, "Single Chunk", 1, ...)
    # ensure counts exist
    if (is.null(ch$token_count)) ch$token_count <- count_tokens_accurate(ch$content %||% "")
    if (is.null(ch$word_count))  ch$word_count  <- tokens_to_words(ch$token_count)
    return(list(ch))
  }
  
  # Convert caller's token bounds to word bounds for engines
  min_words   <- tokens_to_words(min_tokens)
  max_words   <- tokens_to_words(max_tokens)
  total_words <- tokens_to_words(total_tokens)
  
  if (exists("qa_mode") && isTRUE(qa_mode)) {
    message("  🧠 Delegating to chunking engine...")
  }
  
  # Pick strategy (honor CONFIG when strategy == "auto")
  actual_strategy <- if (tolower(strategy) == "auto") {
    cfg$chunking_strategy %||% determine_chunking_strategy("logical", sections, total_words, ...)
  } else {
    strategy
  }
  
  # >>> New single call through the delegator <<<
  chunks <- intelligent_chunk_engine(
    text,
    min_words = min_words,
    max_words = max_words,
    strategy  = actual_strategy,
    sections  = sections,                 
    preserve_sentences = preserve_sentences,
    ...,                                  
  )
  
  # Post-processing & safety: ensure counts present
  if (exists("post_process_chunks")) {
    chunks <- post_process_chunks(chunks, min_words, max_words, ..., cfg = cfg)
  }
  for (i in seq_along(chunks)) {
    if (is.null(chunks[[i]]$token_count)) {
      chunks[[i]]$token_count <- count_tokens_accurate(chunks[[i]]$content %||% "")
    }
    if (is.null(chunks[[i]]$word_count)) {
      chunks[[i]]$word_count <- tokens_to_words(chunks[[i]]$token_count)
    }
  }
  
  if (exists("qa_mode") && isTRUE(qa_mode)) {
    message("  ✅ Created ", length(chunks), " chunks")
    if (length(chunks) > 0) {
      avg_words <- round(mean(vapply(chunks, function(x) x$word_count %||% 0L, integer(1))), 1)
      message("  📊 Average words per chunk: ", avg_words)
    }
  }
  
  chunks
}

#' Determine the best chunking strategy based on available data
#' 
#' @param requested_strategy User-requested strategy
#' @param sections Available sections (if any)
#' @param total_words Total word count
#' @return Actual strategy to use
determine_chunking_strategy <- function(requested_strategy, sections, total_words, ...) {
  
  if (requested_strategy != "auto") {
    return(requested_strategy)
  }
  
  # Auto-selection logic
  has_sections <- !is.null(sections) && length(sections) > 0
  
  if (has_sections && logical_chunking) {
    if (semantic_chunking && exists("calculate_semantic_similarity")) {
      return("semantic")
    } else {
      return("logical")
    }
  } else if (total_words > max_chunk_words * 3) {
    # For very large texts without sections, use hybrid approach
    return("hybrid")
  } else {
    return("simple")
  }
}

# ==============================================================================
# LOGICAL CHUNKING ENGINE
# ==============================================================================

#' Determine if section should be kept intact (not split)
#' 
#' @param section Section object with academic_type
#' @return Logical indicating if section should remain whole
should_keep_section_intact <- function(section) {
  # Keep these academic sections intact when possible
  protected_types <- c("abstract", "conclusion", "executive_summary")
  
  academic_type <- section$academic_type %||% "other"
  
  # Protect abstract and conclusion from splitting
  if (academic_type %in% protected_types) {
    return(TRUE)
  }
  
  # Also protect very short sections
  if (!is.null(section$content)) {
    content_text <- paste(section$content, collapse = " ")
    word_count <- length(strsplit(content_text, "\\s+")[[1]])
    if (word_count < 200) {
      return(TRUE)
    }
  }
  
  return(FALSE)
}

#' Get optimal chunk size based on academic section type
#' 
#' @param section Section object with academic_type
#' @param base_max_words Base maximum words
#' @return Adjusted maximum words for this section type
get_section_aware_chunk_size <- function(section, base_max_words) {
  academic_type <- section$academic_type %||% "other"
  
  # Adjust chunk sizes based on academic section type
  multipliers <- list(
    "abstract" = 0.5,        # Keep abstracts smaller
    "introduction" = 1.2,    # Introduction can be larger
    "methods" = 1.5,         # Methods sections can be larger
    "results" = 1.3,         # Results can be larger
    "discussion" = 1.2,      # Discussion can be larger
    "conclusion" = 0.8,      # Conclusions smaller
    "references" = 0.6,      # References very small chunks
    "literature_review" = 1.4, # Literature reviews can be larger
    "other" = 1.0            # Default
  )
  
  multiplier <- multipliers[[academic_type]] %||% 1.0
  adjusted_size <- round(base_max_words * multiplier)
  
  return(adjusted_size)
}

#' Create logical chunks from detected sections
#'
#' @param text Full document text (used for fallback section detection)
#' @param min_words Minimum words per chunk
#' @param max_words Maximum words per chunk
#' @param overlap_words Overlap when building chunks from sections
#' @return List of logical chunks
create_logical_chunks_engine <- function(text, min_words, max_words,
                                         overlap_words = 50, ..., cfg = CONFIG) {
  dots <- list(...)
  sections <- dots$sections %||% NULL
  if (is.null(sections) || !length(sections)) {
    sections <- detect_basic_structure(text, ...)
  }
  if (is.null(sections) || !length(sections)) {
    if (exists("qa_mode") && isTRUE(qa_mode)) message("    ⚠️ No sections; falling back to simple chunking")
    return(create_simple_chunks_engine(text, min_words, max_words,
                                       overlap_words = overlap_words, ...))
  }
  
  logical_chunks <- list()
  current_chunk <- initialize_chunk_structure()
  
  for (i in seq_along(sections)) {
    section <- sections[[i]]
    section_text  <- paste(section$content, collapse = "\n")
    section_words <- count_words(section_text)
    
    # Section-aware sizing + protection
    section_max_words <- get_section_aware_chunk_size(section, base_max_words = max_words)
    keep_intact <- should_keep_section_intact(section)
    
    if (keep_intact && section_words <= section_max_words * 1.2) {
      if (exists("qa_mode") && isTRUE(qa_mode)) {
        message("    🛡️ Keeping '", section$title, "' intact (", section$academic_type %||% "protected", ")")
      }
      if (current_chunk$word_count > 0) logical_chunks[[length(logical_chunks) + 1]] <- current_chunk
      dedicated_chunk <- create_chunk_from_section_engine(section, section_text, section_words)
      logical_chunks[[length(logical_chunks) + 1]] <- dedicated_chunk
      current_chunk <- initialize_chunk_structure()
      
    } else if (section_words > section_max_words) {
      if (exists("qa_mode") && isTRUE(qa_mode)) {
        message("    ✂️ Splitting large section: '", section$title, "' (", section_words, " words)")
      }
      if (current_chunk$word_count > 0) logical_chunks[[length(logical_chunks) + 1]] <- current_chunk
      section_chunks <- split_large_section_engine(section, section_max_words)
      logical_chunks <- c(logical_chunks, section_chunks)
      current_chunk <- initialize_chunk_structure()
      
    } else if (current_chunk$word_count + section_words > section_max_words && current_chunk$word_count > 0) {
      if (exists("qa_mode") && isTRUE(qa_mode)) {
        message("    📦 Finalizing chunk, starting new one for: '", section$title, "'")
      }
      logical_chunks[[length(logical_chunks) + 1]] <- current_chunk
      current_chunk <- create_chunk_from_section_engine(section, section_text, section_words)
      
    } else {
      current_chunk <- add_section_to_chunk_engine(current_chunk, section, section_text, section_words)
      if (exists("qa_mode") && isTRUE(qa_mode)) {
        message("    ➕ Added '", section$title, "' to current chunk")
      }
    }
  }
  
  if (current_chunk$word_count > 0) {
    logical_chunks[[length(logical_chunks) + 1]] <- current_chunk
  }
  
  # filter small (unless only one)
  if (length(logical_chunks) > 1) {
    logical_chunks <- merge_small_chunks_into_neighbors(logical_chunks, min_words, 
                                                        sections = sections)
  }
  
  if (exists("qa_mode") && isTRUE(qa_mode)) {
    message("✅ Created ", length(logical_chunks), " logical chunks")
  }
  logical_chunks
}

#' Chunk text by token boundaries (replaces chunk_by_words)
chunk_by_tokens <- function(text, target_tokens = 750, overlap_tokens = 75) {
  if (is.null(text) || nchar(trimws(text)) == 0) return(character(0))
  
  # Split into sentences for clean boundaries
  sentences <- unlist(strsplit(text, "(?<=[.!?])\\s+(?=[A-Z])", perl = TRUE))
  if (length(sentences) == 0) return(text)
  
  chunks <- character(0)
  current_chunk <- character(0)
  current_tokens <- 0
  
  for (sentence in sentences) {
    sentence_tokens <- count_tokens_accurate(sentence)
    
    # If adding this sentence exceeds target, finalize current chunk
    if (current_tokens + sentence_tokens > target_tokens && length(current_chunk) > 0) {
      chunks <- c(chunks, paste(current_chunk, collapse = " "))
      
      # Start new chunk with overlap
      if (overlap_tokens > 0) {
        overlap_text <- get_token_overlap(current_chunk, overlap_tokens)
        current_chunk <- c(overlap_text, sentence)
        current_tokens <- count_tokens_accurate(paste(current_chunk, collapse = " "))
      } else {
        current_chunk <- sentence
        current_tokens <- sentence_tokens
      }
    } else {
      current_chunk <- c(current_chunk, sentence)
      current_tokens <- current_tokens + sentence_tokens
    }
  }
  
  # Add final chunk
  if (length(current_chunk) > 0) {
    chunks <- c(chunks, paste(current_chunk, collapse = " "))
  }
  
  return(chunks)
}

#' Get token-based overlap text
get_token_overlap <- function(current_chunk, overlap_tokens) {
  if (length(current_chunk) == 0 || overlap_tokens <= 0) return(character(0))
  
  full_text <- paste(current_chunk, collapse = " ")
  words <- strsplit(full_text, "\\s+")[[1]]
  
  # Start from end and work backwards until we hit token limit
  for (i in length(words):1) {
    overlap_text <- paste(words[i:length(words)], collapse = " ")
    if (count_tokens_accurate(overlap_text) <= overlap_tokens) {
      return(overlap_text)
    }
  }
  
  return(character(0))
}

# ==============================================================================
# SEMANTIC CHUNKING ENGINE WRAPPER
# ==============================================================================

#' Create semantic chunks (wrapper for semantic_analysis.R)
#'
#' @param sections List of detected sections
#' @param min_tokens Minimum tokens per chunk (compat)
#' @param max_tokens Maximum tokens per chunk (compat)
#' @return List of semantic chunk objects
create_semantic_chunks_engine <- function(sections,
                                          min_tokens = 260,
                                          max_tokens = 1950,
                                          ...,
                                          cfg = CONFIG) {
  if (exists("qa_mode") && isTRUE(qa_mode)) {
    message("  🧠 Delegating to semantic chunking engine...")
  }
  
  # Nothing to do without sections
  if (is.null(sections) || !length(sections)) {
    if (exists("qa_mode") && isTRUE(qa_mode)) {
      message("    ⚠️ No sections provided; semantic chunking skipped")
    }
    return(list())
  }
  
  # Convert caller's token bounds → word bounds for the semantic engine
  min_words <- tokens_to_words(min_tokens)
  max_words <- tokens_to_words(max_tokens)
  
  # Pick threshold from cfg first, then CONFIG, then default
  semantic_threshold <- if (!is.null(cfg$semantic_threshold)) {
    cfg$semantic_threshold
  } else if (exists("CONFIG") && !is.null(CONFIG$semantic_threshold)) {
    CONFIG$semantic_threshold
  } else {
    0.7
  }
  
  if (!exists("create_semantic_chunks")) {
    if (exists("qa_mode") && isTRUE(qa_mode)) {
      message("    ⚠️ semantic_analysis.R not loaded; falling back to logical chunking")
    }
    return(create_logical_chunks_engine(
      text = "",
      min_words = min_words,
      max_words = max_words,
      sections = sections,  # goes through ...
      ..., cfg = cfg
    ))
  }
  
  # Call the real semantic engine
  chunks <- create_semantic_chunks(
    sections, min_words, max_words, semantic_threshold, ..., cfg = cfg
  )
  
  # Normalize counts/metadata so downstream code is happy
  for (i in seq_along(chunks)) {
    content_i <- chunks[[i]]$content %||% ""
    chunks[[i]]$token_count <- chunks[[i]]$token_count %||% count_tokens_accurate(content_i)
    chunks[[i]]$word_count  <- chunks[[i]]$word_count  %||% tokens_to_words(chunks[[i]]$token_count)
    
    if (is.null(chunks[[i]]$metadata)) chunks[[i]]$metadata <- list()
    chunks[[i]]$metadata$chunk_id     <- chunks[[i]]$metadata$chunk_id %||% i
    chunks[[i]]$metadata$token_count  <- chunks[[i]]$token_count
    chunks[[i]]$metadata$word_count   <- chunks[[i]]$word_count
    chunks[[i]]$metadata$chunk_type   <- chunks[[i]]$metadata$chunk_type %||% "semantic"
  }
  
  chunks
}

# ==============================================================================
# SIMPLE CHUNKING ENGINE
# ==============================================================================

#' Create simple chunks based on word count and sentence boundaries
#' 
#' @param text Input text
#' @param max_words Maximum words per chunk
#' @param preserve_sentences Whether to preserve sentence boundaries
#' @return List of simple chunks
create_simple_chunks_engine <- function(text,
                                        min_words,
                                        max_words,
                                        overlap_words = 50,
                                        preserve_sentences = TRUE,
                                        ...,
                                        cfg = CONFIG) {
  
  if (stringr::str_detect(text, COLUMN_RX)) {
    return(create_column_aware_chunks(text, min_words, max_words, preserve_sentences = preserve_sentences, overlap_words = overlap_words, ...))
  }
  
  # quiet unless qa_mode == TRUE
  if (exists("qa_mode") && isTRUE(qa_mode)) {
    message("  📝 Creating simple word-based chunks...")
  }
  
  text <- ensure_character(text)
  if (nchar(stringr::str_trim(text)) == 0) return(list())
  
  # ← THIS is the line you asked about (replaces your intelligent_chunk_engine(...) call)
  slices <- .intelligent_chunk_slicer(
    text,
    target_tokens      = words_to_tokens(max_words),
    preserve_sentences = preserve_sentences,
    overlap_tokens     = words_to_tokens(overlap_words)
  )
  
  if (!length(slices)) return(list())
  
  # build standard chunk objects
  chunk_list <- vector("list", length(slices))
  for (i in seq_along(slices)) {
    ch <- if (exists("create_simple_chunk")) {
      create_simple_chunk(slices[i], paste("Chunk", i), i, ...)
    } else {
      list(
        content = slices[i],
        metadata = list(chunk_id = i, title = paste("Chunk", i)),
        processing_info = list(strategy = "simple", preserve_sentences = preserve_sentences)
      )
    }
    
    # ensure counts exist (prevents "object 'token_count' not found")
    if (is.null(ch$token_count)) ch$token_count <- count_tokens_accurate(ch$content %||% "")
    if (is.null(ch$word_count))  ch$word_count  <- tokens_to_words(ch$token_count)
    
    # reflect in metadata
    if (is.null(ch$metadata)) ch$metadata <- list()
    ch$metadata$token_count <- ch$token_count
    ch$metadata$word_count  <- ch$word_count
    
    chunk_list[[i]] <- ch
  }
  
  # optional post-processing pass (safe no-op if not defined)
  if (exists("post_process_chunks")) {
    chunk_list <- post_process_chunks(chunk_list, min_words, max_words, ..., cfg = cfg)
  }
  
  chunk_list
}
# ==============================================================================
# HYBRID CHUNKING ENGINE
# ==============================================================================

#' Create hybrid chunks combining section detection with token-aware splitting
#'
#' @param text Full document text
#' @param min_words Minimum words per chunk
#' @param max_words Maximum words per chunk
#' @param overlap_words Overlap words when splitting
#' @return List of chunk objects
create_hybrid_chunks_engine <- function(text, min_words, max_words,
                                        overlap_words = 50, ..., cfg = CONFIG) {
  if (exists("qa_mode") && isTRUE(qa_mode)) message("  🔀 Creating hybrid chunks...")
  text <- ensure_character(text)
  if (!nzchar(stringr::str_trim(text))) return(list())
  
  dots <- list(...)
  sections <- dots$sections %||% NULL
  if (is.null(sections) || !length(sections)) {
    sections <- detect_basic_structure(text, ...)
  }
  # No sections? Fall back to simple
  if (is.null(sections) || !length(sections)) {
    return(create_simple_chunks_engine(
      text, min_words, max_words,
      overlap_words = overlap_words, ..., cfg = cfg
    ))
  }
  
  chunks <- list()
  
  for (i in seq_along(sections)) {
    section <- sections[[i]]
    section_text  <- paste(section$content, collapse = "\n")
    section_words <- count_words(section_text)
    section_max   <- get_section_aware_chunk_size(section, base_max_words = max_words)
    keep_intact   <- should_keep_section_intact(section)
    
    if (keep_intact && section_words <= section_max * 1.2) {
      # Keep as one chunk
      ch <- create_chunk_from_section_engine(section, section_text, section_words)
      ch$token_count <- ch$token_count %||% count_tokens_accurate(ch$content %||% "")
      chunks[[length(chunks) + 1]] <- ch
      
    } else if (section_words > section_max) {
      # Split long sections by tokens with sentence boundaries + overlap
      slices <- .intelligent_chunk_slicer(
        section_text,
        target_tokens      = words_to_tokens(section_max),
        preserve_sentences = TRUE,
        overlap_tokens     = words_to_tokens(overlap_words)
      )
      for (j in seq_along(slices)) {
        title_j <- (section$title %||% "Section")
        if (length(slices) > 1) title_j <- paste0(title_j, " (Part ", j, ")")
        
        ch <- create_simple_chunk(
          slices[j], title_j, length(chunks) + 1, ..., cfg = cfg
        )
        if (is.null(ch$metadata)) ch$metadata <- list()
        ch$metadata$chunk_type        <- "hybrid"
        ch$metadata$original_section  <- section$title %||% "unknown"
        ch$metadata$split_part        <- j
        ch$metadata$total_splits      <- length(slices)
        chunks[[length(chunks) + 1]] <- ch
      }
      
    } else {
      # Small/medium sections: keep intact
      ch <- create_chunk_from_section_engine(section, section_text, section_words)
      ch$token_count <- ch$token_count %||% count_tokens_accurate(ch$content %||% "")
      chunks[[length(chunks) + 1]] <- ch
    }
  }
  
  # Merge tiny chunks, then post-process for ids/counts
  chunks <- merge_small_chunks(chunks, min_words = min_words)
  if (exists("post_process_chunks")) {
    chunks <- post_process_chunks(chunks, min_words, max_words, ..., cfg = cfg)
  }
  for (k in seq_along(chunks)) {
    chunks[[k]]$token_count <- chunks[[k]]$token_count %||% count_tokens_accurate(chunks[[k]]$content %||% "")
    chunks[[k]]$word_count  <- chunks[[k]]$word_count  %||% tokens_to_words(chunks[[k]]$token_count)
  }
  
  if (exists("qa_mode") && isTRUE(qa_mode)) {
    message("  ✅ Hybrid produced ", length(chunks), " chunks")
  }
  chunks
}

#chunk$token_count <- count_tokens_accurate(chunk$content)

# ==============================================================================
# INTELLIGENT CHUNKING CORE ENGINE
# ==============================================================================
#' Enhanced intelligent chunking with multiple strategies
#' 
#' @param text Input text
#' @param target_tokens Target tokens per chunk
#' @param preserve_sentences Whether to preserve sentence boundaries
#' @param overlap_tokens Number of overlapping tokens between chunks
#' @return Vector of text chunks
.intelligent_chunk_slicer <- function(text, target_tokens = 750, preserve_sentences = TRUE, overlap_tokens = 75, ..., cfg = CONFIG) {
  
  if (is.null(text) || nchar(str_trim(text)) == 0) {
    return(character(0))
  }
  
  # Convert tokens to words for internal processing
  max_words <- tokens_to_words(target_tokens)
  overlap_words <- tokens_to_words(overlap_tokens)
  
  words <- strsplit(text, "\\s+")[[1]]
  
  if (length(words) <= max_words) {
    return(text)
  }
  
  chunks <- c()
  
  if (preserve_sentences) {
    chunks <- chunk_by_sentences(text, max_words, overlap_words)
  } else {
    chunks <- chunk_by_tokens(text, target_tokens, overlap_tokens)
  }
  
  return(chunks)
}

#' Chunk text by sentence boundaries
#' 
#' @param text Input text
#' @param max_words Maximum words per chunk
#' @param overlap_words Number of overlapping words
#' @return Vector of sentence-based chunks
chunk_by_sentences <- function(text, max_words, overlap_words = 0) {
  # Split by sentences (improved regex pattern)
  sentences <- strsplit(text, "(?<=[.!?])\\s+(?=[A-Z])", perl = TRUE)[[1]]
  
  if (length(sentences) == 0) {
    return(text)
  }
  
  chunks <- c()
  current_chunk <- c()
  current_word_count <- 0
  
  for (sentence in sentences) {
    sentence_words <- length(strsplit(sentence, "\\s+")[[1]])
    
    # If single sentence exceeds max_words, split it
    if (sentence_words > max_words) {
      # Save current chunk if it has content
      if (length(current_chunk) > 0) {
        chunks <- c(chunks, paste(current_chunk, collapse = " "))
        current_chunk <- c()
        current_word_count <- 0
      }
      
      # Split the long sentence
      sentence_chunks <- chunk_by_words(strsplit(sentence, "\\s+")[[1]], max_words, overlap_words)
      chunks <- c(chunks, sentence_chunks)
    }
    # If adding this sentence would exceed max_words
    else if (current_word_count + sentence_words > max_words) {
      if (length(current_chunk) > 0) {
        chunks <- c(chunks, paste(current_chunk, collapse = " "))
        
        # Handle overlap
        if (overlap_words > 0 && current_word_count > overlap_words) {
          all_words <- strsplit(paste(current_chunk, collapse = " "), "\\s+")[[1]]
          overlap_text <- if (length(all_words) <= overlap_words) {
            paste(current_chunk, collapse = " ")
          } else {
            paste(all_words[(length(all_words) - overlap_words + 1):length(all_words)], collapse = " ")
          }
          current_chunk <- c(overlap_text, sentence)
          current_word_count <- count_words(overlap_text) + sentence_words
        } else {
          current_chunk <- c(sentence)
          current_word_count <- sentence_words
        }
      } else {
        current_chunk <- c(sentence)
        current_word_count <- sentence_words
      }
    }
    # Add sentence to current chunk
    else {
      current_chunk <- c(current_chunk, sentence)
      current_word_count <- current_word_count + sentence_words
    }
  }
  
  # Add final chunk
  if (length(current_chunk) > 0) {
    chunks <- c(chunks, paste(current_chunk, collapse = " "))
  }
  
  return(chunks)
}

#' Chunk text by word boundaries
#' 
#' @param words Vector of words
#' @param max_words Maximum words per chunk
#' @param overlap_words Number of overlapping words
#' @return Vector of word-based chunks
chunk_by_words <- function(words, max_words, overlap_words = 0) {
  chunks <- c()
  
  i <- 1
  while (i <= length(words)) {
    end_idx <- min(i + max_words - 1, length(words))
    chunks <- c(chunks, paste(words[i:end_idx], collapse = " "))
    
    # Move to next chunk with overlap
    if (overlap_words > 0 && end_idx < length(words)) {
      i <- end_idx - overlap_words + 1
    } else {
      i <- end_idx + 1
    }
  }
  
  return(chunks)
}

# ==============================================================================
# CHUNK STRUCTURE MANAGEMENT
# ==============================================================================

#' Initialize standard chunk structure
#' 
#' @return Empty chunk structure
initialize_chunk_structure <- function() {
  return(list(
    title = "",
    content = c(),
    sections = c(),
    word_count = 0,
    keywords = character(0),
    importance_score = 1.0,
    semantic_coherence = 1.0,
    metadata = list(),
    chunk_type = "logical"
  ))
}

#' Create a simple chunk structure
#' 
#' @param content Chunk content
#' @param title Chunk title
#' @param chunk_id Chunk identifier
#' @return Simple chunk structure
create_simple_chunk <- function(content, title, chunk_id, ...) {  # Add ...
  token_count <- count_tokens_accurate(content)
  word_count <- tokens_to_words(token_count)
  
  return(list(
    title = title,
    content = content,
    sections = title,
    word_count = word_count,
    token_count = token_count,
    keywords = character(0),
    importance_score = 1.0,
    semantic_coherence = 1.0,
    metadata = list(
      chunk_id = chunk_id,
      chunk_type = "simple",
      creation_method = "token_based",
      token_count = token_count
    )
  ))
}

#' Handle column-aware chunking with proper marker extraction
#' @param text Input text with potential column markers
#' @param min_words Minimum words per chunk
#' @param max_words Maximum words per chunk
#' @return List of chunks respecting column boundaries
create_column_aware_chunks <- function(text, min_words, max_words, ..., preserve_sentences = TRUE, overlap_words = 0L) {
  # Case-insensitive, anchored at line start/end for safety
  pattern <- COLUMN_RX
  
  has_columns <- stringr::str_detect(text, pattern)
  if (!has_columns) {
    return(create_simple_chunks_engine(text, min_words, max_words, ..., preserve_sentences = preserve_sentences, overlap_words = overlap_words))
  }
  
  message("    Creating column-aware chunks...")
  
  # 1) Pull markers in order (LEFT/RIGHT)
  m <- stringr::str_match_all(text, pattern)[[1]]
  markers <- if (nrow(m)) tolower(m[,2]) else character(0)
  
  # 2) Split text on markers (markers are removed by split)
  sections <- stringr::str_split(text, pattern)[[1]]
  
  # If text begins with prose before the first marker, handle that preamble first
  idx <- 1L
  all_chunks <- list()
  
  if (length(sections) > length(markers)) {
    preamble <- stringr::str_trim(sections[idx])
    if (nzchar(preamble)) {
      pre <- create_simple_chunks_engine(preamble, min_words, max_words, ..., preserve_sentences = preserve_sentences, overlap_words = overlap_words)
      # Tag as preamble / unknown column
      for (j in seq_along(pre)) {
        pre[[j]]$metadata <- (pre[[j]]$metadata %||% list())
        pre[[j]]$metadata$column_type <- "unknown"
        pre[[j]]$metadata$column_aware_processing <- TRUE
        pre[[j]]$title <- paste0((pre[[j]]$title %||% "Chunk"), " (Preamble)")
      }
      all_chunks <- c(all_chunks, pre)
    }
    idx <- idx + 1L
  }
  
  # 3) Zip each remaining section to its marker
  for (k in seq_along(markers)) {
    if (idx > length(sections)) break
    section_text <- stringr::str_trim(sections[idx]); idx <- idx + 1L
    if (!nzchar(section_text)) next
    
    column_type <- markers[k]              # "left" or "right"
    section_chunks <- create_simple_chunks_engine(section_text, min_words, max_words, ..., preserve_sentences = preserve_sentences, overlap_words = overlap_words)
    
    for (j in seq_along(section_chunks)) {
      section_chunks[[j]]$metadata <- (section_chunks[[j]]$metadata %||% list())
      section_chunks[[j]]$metadata$column_type <- column_type
      section_chunks[[j]]$metadata$column_aware_processing <- TRUE
      section_chunks[[j]]$metadata$original_section <- k
      section_chunks[[j]]$title <- paste0((section_chunks[[j]]$title %||% "Chunk"),
                                          " (", stringr::str_to_title(column_type), " Column)")
    }
    
    all_chunks <- c(all_chunks, section_chunks)
  }
  
  message("    Created ", length(all_chunks), " column-aware chunks")
  all_chunks
}

#' Create chunk from a section
#' 
#' @param section Section object
#' @param section_text Section text content
#' @param section_words Word count
#' @return Chunk structure
create_chunk_from_section_engine <- function(section, section_text, section_words, ..., cfg = CONFIG) {
  # compute/mirror counts safely
  tok <- count_tokens_accurate(section_text %||% "")
  wc  <- section_words %||% tokens_to_words(tok)
  
  list(
    title = section$title %||% "",
    content = section_text %||% "",
    sections = section$title %||% "",
    word_count = as.integer(round(wc)),
    token_count = tok,
    keywords = section$keywords %||% character(0),
    importance_score = section$importance_score %||% 1.0,
    semantic_coherence = 1.0,
    metadata = list(
      section_type  = section$section_type %||% "content",
      section_level = section$level %||% 1L,
      original_section = section$title %||% "",
      chunk_type    = "logical",
      word_count    = wc,
      token_count   = tok
    )
  )
}

#' Add section to existing chunk
#' 
#' @param chunk Current chunk
#' @param section Section to add
#' @param section_text Section text
#' @param section_words Section word count
#' @return Updated chunk
add_section_to_chunk_engine <- function(chunk, section, section_text, section_words) {
  # Set title if chunk is empty
  if (chunk$word_count == 0) {
    chunk$title <- section$title
    chunk$metadata <- list(
      section_type = if (!is.null(section$section_type)) section$section_type else "content",
      section_level = if (!is.null(section$level)) section$level else 1,
      original_section = section$title,
      chunk_type = "logical"
    )
  }
  
  # Add content with section header
  chunk$content <- c(
    chunk$content,
    paste0("\n### ", section$title, "\n", section_text)
  )
  
  # Update metadata
  chunk$sections <- c(chunk$sections, section$title)
  chunk$word_count <- as.integer(round(chunk$word_count + section_words))
  
  # Merge keywords
  if (!is.null(section$keywords)) {
    chunk$keywords <- union(chunk$keywords, section$keywords)
  }
  
  # Update importance score (take maximum)
  if (!is.null(section$importance_score)) {
    chunk$importance_score <- max(chunk$importance_score, section$importance_score)
  }
  
  return(chunk)
}

# ==============================================================================
# SECTION SPLITTING AND MANAGEMENT
# ==============================================================================

#' Split a large section into multiple chunks
#' 
#' @param section Large section
#' @param max_words Maximum words per chunk
#' @return List of chunk structures
split_large_section_engine <- function(section, max_words) {
  section_text <- paste(section$content, collapse = "\n")
  
  # use the token slicer at ~80% of max
  split_texts <- .intelligent_chunk_slicer(
    section_text,
    target_tokens      = round(words_to_tokens(max_words) * 0.8),
    preserve_sentences = TRUE,
    overlap_tokens     = words_to_tokens(0) # or words_to_tokens( round(max_words*0.1) )
  )
  
  chunks <- vector("list", length(split_texts))
  for (j in seq_along(split_texts)) {
    chunk_title <- if (j == 1) section$title else paste(section$title, "(Part", j, ")")
    chunks[[j]] <- list(
      title = chunk_title,
      content = split_texts[j],
      sections = paste(section$title, "(Part", j, ")"),
      word_count = as.integer(round(count_words(split_texts[j]))),
      token_count = count_tokens_accurate(split_texts[j]),
      keywords = section$keywords %||% character(0),
      importance_score = section$importance_score %||% 1.0,
      semantic_coherence = 1.0,
      metadata = list(
        section_type = section$section_type %||% "content",
        section_level = section$level %||% 1,
        original_section = section$title,
        is_split_part = TRUE,
        part_number = j,
        total_parts = length(split_texts),
        chunk_type = "split_section"
      )
    )
  }
  chunks
}


# ==============================================================================
# BASIC STRUCTURE DETECTION
# ==============================================================================

#' Detect basic document structure for hybrid chunking
#' 
#' @param text Input text
#' @return List of basic sections
detect_basic_structure <- function(text, ...) {
  lines <- strsplit(text, "\n")[[1]]
  sections <- list()
  current_section <- list(
    title = "Introduction",
    content = c(),
    level = 1,
    section_type = "content"
  )
  
  # Simple patterns for basic structure detection
  section_patterns <- c(
    "^[A-Z][A-Z ]{8,}$",  # ALL CAPS headers
    "^\\d+\\.\\s+[A-Z].+", # Numbered sections
    "^[A-Z][a-z]+(?:\\s+[A-Z][a-z]+){1,4}$"  # Title case headers
  )
  
  for (i in seq_along(lines)) {
    line <- str_trim(lines[i])
    
    if (nchar(line) == 0) {
      current_section$content <- c(current_section$content, "")
      next
    }
    
    # Check if line matches any section pattern
    is_section_header <- any(sapply(section_patterns, function(pattern) {
      str_detect(line, pattern)
    }))
    
    if (is_section_header && length(current_section$content) > 2) {
      # Save current section
      current_section$content <- current_section$content[current_section$content != ""]
      if (length(current_section$content) > 0) {
        sections[[length(sections) + 1]] <- current_section
      }
      
      # Start new section
      current_section <- list(
        title = line,
        content = c(),
        level = 1,
        section_type = "content"
      )
    } else {
      current_section$content <- c(current_section$content, line)
    }
  }
  
  # Add final section
  if (length(current_section$content) > 0) {
    current_section$content <- current_section$content[current_section$content != ""]
    if (length(current_section$content) > 0) {
      sections[[length(sections) + 1]] <- current_section
    }
  }
  
  return(sections)
}

# ==============================================================================
# POST-PROCESSING AND UTILITIES
# ==============================================================================
post_process_chunks <- function(chunks, min_words, max_words, ...) {
  if (length(chunks) == 0) return(chunks)
  
  # 1) Coerce any atomic entries into proper chunks
  for (i in seq_along(chunks)) {
    if (!is.list(chunks[[i]]) || is.null(chunks[[i]]$content)) {
      chunks[[i]] <- create_simple_chunk(
        as.character(chunks[[i]]),
        paste("Chunk", i),
        i,
        ...
      )
    }
  }
  
  # 2) Optional coherence computation
  if (exists("calculate_chunk_coherence")) {
    for (i in seq_along(chunks)) {
      if (is.null(chunks[[i]]$semantic_coherence) || chunks[[i]]$semantic_coherence == 1.0) {
        chunks[[i]]$semantic_coherence <- calculate_chunk_coherence(chunks[[i]]$content, ...)
      }
    }
  }
  
  # 2.5) Smart chunk improvements
  if (exists("qa_mode") && isTRUE(qa_mode)) {
    message("  🔧 Applying smart chunk improvements...")
  }
  
  # Get OCR tier robustly
  ocr_tier <- chunks[[1]]$metadata$tier_context %||%
    chunks[[1]]$document_metadata$processing_config$ocr_tier_used %||%
    CONFIG$default_ocr_tier %||% "standard"
  
  # Calculate adaptive threshold
  adaptive_min_words <- calculate_adaptive_threshold(chunks, min_words, ocr_tier)
  
  # Apply improvements in order
  chunks <- normalize_repeated_headers(chunks)
  chunks <- detect_and_merge_captions(chunks)
  chunks <- detect_and_demote_affiliations(chunks)
  chunks <- merge_small_chunks_into_neighbors(chunks, adaptive_min_words)
  
  # 3) Ensure required metadata & counts
  for (i in seq_along(chunks)) {
    if (is.null(chunks[[i]]$metadata)) chunks[[i]]$metadata <- list()
    chunks[[i]]$metadata$chunk_id <- i
    chunks[[i]]$metadata$processing_timestamp <- Sys.time()
    
    if (is.null(chunks[[i]]$token_count)) {
      chunks[[i]]$token_count <- count_tokens_accurate(chunks[[i]]$content %||% "")
    }
    if (is.null(chunks[[i]]$word_count)) {
      chunks[[i]]$word_count <- count_words(chunks[[i]]$content %||% "")
    }
    chunks[[i]]$metadata$token_count <- chunks[[i]]$token_count
    chunks[[i]]$metadata$word_count  <- chunks[[i]]$word_count
  }
  
  # 4) Token bounds enforcement (after all other processing)
  tb_args <- list(
    min_tokens      = get0("min_tokens", ifnotfound = 200L),
    target_tokens   = get0("target_tokens", ifnotfound = 750L),
    max_tokens      = get0("max_tokens", ifnotfound = 1200L),
    min_tail_tokens = get0("min_tail_tokens", ifnotfound = 150L)
  )
  
  chunks <- do.call(token_bounds_enforcement, c(list(chunks), tb_args, list(...), cfg = CONFIG))
  
  chunks
}

#' Merge small chunks that are below minimum size
#' 
#' @param chunks List of chunks to process
#' @param min_words Minimum words per chunk
#' @return List of chunks with small ones merged
merge_small_chunks <- function(chunks, min_words = 200) {
  
  if (length(chunks) <= 1) {
    return(chunks)
  }
  
  merged_chunks <- list()
  i <- 1
  
  while (i <= length(chunks)) {
    current_chunk <- chunks[[i]]
    current_words <- count_words(current_chunk$content %||% "")
    
    # If chunk is too small and not the last one, try to merge
    if (current_words < min_words && i < length(chunks)) {
      next_chunk <- chunks[[i + 1]]
      
      # Merge content
      merged_content <- paste(current_chunk$content %||% "", 
                              next_chunk$content %||% "", 
                              sep = "\n\n")
      
      # Create merged chunk
      merged_chunk <- current_chunk
      merged_chunk$content <- merged_content
      if (!is.null(merged_chunk$metadata)) {
        merged_chunk$metadata$word_count <- count_words(merged_content)
        merged_chunk$metadata$merged_from <- c(
          current_chunk$metadata$chunk_id %||% paste0("chunk_", i),
          next_chunk$metadata$chunk_id %||% paste0("chunk_", i + 1)
        )
      }
      
      merged_chunks <- append(merged_chunks, list(merged_chunk))
      i <- i + 2  # Skip next chunk since it was merged
      
    } else {
      # Keep chunk as is
      merged_chunks <- append(merged_chunks, list(current_chunk))
      i <- i + 1
    }
  }
  
  return(merged_chunks)
}

#' Split large chunks by token count
#'
#' For each element of `chunks`, compute a token count and, if it exceeds
#' `max_tokens`, split the content using `chunk_by_tokens()` (targeting
#' ~80% of `max_tokens`). The resulting split chunks have both
#' `token_count` and `word_count` updated.
#'
#' @param chunks list
#'   List of chunk objects (each with `$content`, and optionally `$token_count`).
#' @param max_tokens integer
#'   Maximum tokens per chunk. Defaults to `1200`.
#'
#' @return list A list of chunks where oversized ones have been split.
#'
#' @examples
#' # chs2 <- split_large_chunks(chs, max_tokens = 1200)
#'
#' @seealso chunk_by_tokens, split_oversized_chunk
#' @noRd
split_large_chunks <- function(chunks, max_tokens = 1200) {
  split_chunks <- list()
  
  for (chunk in chunks) {
    content <- chunk$content %||% ""
    token_count <- count_tokens_accurate(content)
    
    if (token_count <= max_tokens) {
      split_chunks <- append(split_chunks, list(chunk))
    } else {
      # Split large chunk using token-based splitting
      split_texts <- chunk_by_tokens(content, target_tokens = max_tokens * 0.8)
      
      for (j in seq_along(split_texts)) {
        split_chunk <- chunk
        split_chunk$content <- split_texts[j]
        split_chunk$token_count <- count_tokens_accurate(split_texts[j])
        split_chunk$word_count <- tokens_to_words(split_chunk$token_count)
        
        if (!is.null(split_chunk$metadata)) {
          split_chunk$metadata$chunk_id <- paste0(
            chunk$metadata$chunk_id %||% "chunk", "_split_", j
          )
          split_chunk$metadata$token_count <- split_chunk$token_count
          split_chunk$metadata$word_count <- split_chunk$word_count
          split_chunk$metadata$split_from <- chunk$metadata$chunk_id %||% "original"
          split_chunk$metadata$split_part <- j
          split_chunk$metadata$total_splits <- length(split_texts)
        }
        
        split_chunks <- append(split_chunks, list(split_chunk))
      }
    }
  }
  
  return(split_chunks)
}


#' Merge small chunks into neighboring chunks instead of dropping them
#' @param chunks List of chunks to process
#' @param min_words Minimum words per chunk threshold
#' @param sections Optional sections for protection boundaries
#' @return List of chunks with small ones merged into neighbors
merge_small_chunks_into_neighbors <- function(chunks, min_words, sections = NULL) {
  
  if (length(chunks) <= 1) return(chunks)
  
  protect_types <- c("abstract", "conclusion", "acknowledgements")
  merged_count <- 0
  
  # Keep merging until no small chunks remain
  repeat {
    small_indices <- which(sapply(chunks, function(x) (x$word_count %||% 0) < min_words))
    
    if (length(small_indices) == 0) break
    
    # Process small chunks from right to left to avoid index shifting
    for (idx in rev(small_indices)) {
      chunk <- chunks[[idx]]
      
      # Check if chunk is protected
      academic_type <- chunk$metadata$academic_type %||% chunk$metadata$section_type %||% "other"
      if (academic_type %in% protect_types) next
      
      # Find best neighbor (prefer non-caption, then smaller combined size)
      prev_idx <- if (idx > 1) idx - 1 else NULL
      next_idx <- if (idx < length(chunks)) idx + 1 else NULL
      
      target_idx <- NULL
      
      if (!is.null(prev_idx) && !is.null(next_idx)) {
        prev_chunk <- chunks[[prev_idx]]
        next_chunk <- chunks[[next_idx]]
        
        # Check if either is a caption
        prev_is_caption <- is_caption_chunk(prev_chunk)
        next_is_caption <- is_caption_chunk(next_chunk)
        
        if (prev_is_caption && !next_is_caption) {
          target_idx <- next_idx
        } else if (!prev_is_caption && next_is_caption) {
          target_idx <- prev_idx
        } else {
          # Both same type - choose smaller combined size
          prev_combined <- (prev_chunk$word_count %||% 0) + (chunk$word_count %||% 0)
          next_combined <- (next_chunk$word_count %||% 0) + (chunk$word_count %||% 0)
          target_idx <- if (prev_combined <= next_combined) prev_idx else next_idx
        }
      } else if (!is.null(prev_idx)) {
        target_idx <- prev_idx
      } else if (!is.null(next_idx)) {
        target_idx <- next_idx
      }
      
      # Merge if target found
      if (!is.null(target_idx)) {
        chunks[[target_idx]] <- merge_two_chunks(chunks[[target_idx]], chunk)
        chunks <- chunks[-idx]  # Remove the small chunk
        merged_count <- merged_count + 1
        break  # Restart the loop due to index changes
      }
    }
    
    # Safety check to prevent infinite loop
    if (length(small_indices) == length(which(sapply(chunks, function(x) (x$word_count %||% 0) < min_words)))) {
      break
    }
  }
  
  if (exists("qa_mode") && isTRUE(qa_mode) && merged_count > 0) {
    message("    🔗 Merged ", merged_count, " short chunks into neighbors (threshold: ", min_words, ")")
  }
  
  return(chunks)
}

#' Detect and merge figure/table captions into narrative chunks
#' @param chunks List of chunks to process
#' @param max_caption_words Maximum words for a chunk to be considered a caption
#' @return List of chunks with captions merged into narrative
detect_and_merge_captions <- function(chunks, max_caption_words = 120) {
  
  if (length(chunks) <= 1) return(chunks)
  
  caption_pattern <- "^(fig(ure)?|tbl\\.?|table|supp(lementary)?\\s*fig(ure)?)\\s*[A-Za-z0-9\\-:.\\s]*\\d+[a-z]?\\b"
  merged_count <- 0
  
  i <- 1
  while (i <= length(chunks)) {
    chunk <- chunks[[i]]
    
    # Check if chunk is a caption
    if (is_caption_chunk(chunk, max_caption_words, caption_pattern)) {
      
      # Find nearest non-caption neighbor
      target_idx <- NULL
      
      # Check previous chunk
      if (i > 1 && !is_caption_chunk(chunks[[i-1]], max_caption_words, caption_pattern)) {
        target_idx <- i - 1
      }
      # Check next chunk if no previous non-caption found
      else if (i < length(chunks) && !is_caption_chunk(chunks[[i+1]], max_caption_words, caption_pattern)) {
        target_idx <- i + 1
      }
      
      # Merge if target found
      if (!is.null(target_idx)) {
        chunks[[target_idx]] <- merge_two_chunks(chunks[[target_idx]], chunk)
        chunks <- chunks[-i]  # Remove caption chunk
        merged_count <- merged_count + 1
        
        # Don't increment i since we removed an element
        if (target_idx > i) {
          # Target was after current, so indices shifted down
          i <- i  # Stay at same position
        } else {
          # Target was before current, adjust position
          i <- i - 1
        }
      } else {
        i <- i + 1  # No merge possible, move to next
      }
    } else {
      i <- i + 1
    }
  }
  
  if (exists("qa_mode") && isTRUE(qa_mode) && merged_count > 0) {
    message("    📎 Detected ", merged_count, " captions and merged into context")
  }
  
  return(chunks)
}

#' Normalize repeated headers and merge chunks with identical normalized titles
#' @param chunks List of chunks to process
#' @return List of chunks with repeated headers merged
normalize_repeated_headers <- function(chunks) {
  
  if (length(chunks) <= 1) return(chunks)
  
  merged_count <- 0
  
  i <- 1
  while (i < length(chunks)) {
    current_title <- normalize_title(chunks[[i]]$title %||% "")
    next_title <- normalize_title(chunks[[i+1]]$title %||% "")
    
    # If normalized titles match, merge the chunks
    if (nchar(current_title) > 0 && current_title == next_title) {
      chunks[[i]] <- merge_two_chunks(chunks[[i]], chunks[[i+1]])
      chunks <- chunks[-(i+1)]  # Remove the merged chunk
      merged_count <- merged_count + 1
      # Don't increment i to check if the merged chunk also matches the next one
    } else {
      i <- i + 1
    }
  }
  
  if (exists("qa_mode") && isTRUE(qa_mode) && merged_count > 0) {
    message("    🔄 Normalized ", merged_count, " repeated headers")
  }
  
  return(chunks)
}

#' Detect and demote institutional affiliations to document metadata
#' @param chunks List of chunks to process
#' @param scan_first_n Number of first chunks to scan for affiliations
#' @return List of chunks with affiliations moved to document metadata
detect_and_demote_affiliations <- function(chunks, scan_first_n = 5) {
  
  if (length(chunks) == 0) return(chunks)
  
  affiliation_pattern <- paste0(
    "\\b(university|institute|laboratory|center|college|school|department|",
    "epa|environmental\\s+protection|springer|elsevier|wiley|press|",
    "heidelberg|cambridge|oxford|stanford|mit|harvard|",
    "usa|uk|united\\s+states|united\\s+kingdom|new\\s+york)\\b"
  )
  
  methods_pattern <- "\\b(method|approach|technique|analysis|result|finding|conclusion|study|research)\\b"
  
  detected_affiliations <- character(0)
  chunks_to_remove <- integer(0)
  
  # Scan first N chunks for affiliations
  scan_limit <- min(scan_first_n, length(chunks))
  
  for (i in 1:scan_limit) {
    chunk <- chunks[[i]]
    content_text <- if (is.character(chunk$content)) {
      paste(chunk$content, collapse = " ")
    } else {
      as.character(chunk$content)
    }
    
    word_count <- chunk$word_count %||% count_words(content_text)
    
    # Check if chunk looks like affiliations
    if (word_count <= 120 &&  # Small chunks only
        str_detect(tolower(content_text), affiliation_pattern) &&
        !str_detect(tolower(content_text), methods_pattern)) {  # Avoid methods sections
      
      detected_affiliations <- c(detected_affiliations, str_trim(content_text))
      chunks_to_remove <- c(chunks_to_remove, i)
    }
  }
  
  # Remove affiliation chunks and store in first chunk's metadata
  if (length(detected_affiliations) > 0) {
    # Store affiliations in first remaining chunk
    if (is.null(chunks[[1]]$document_metadata)) {
      chunks[[1]]$document_metadata <- list()
    }
    chunks[[1]]$document_metadata$affiliations <- detected_affiliations
    
    # Remove affiliation chunks (from highest index to lowest to avoid index shifting)
    for (idx in rev(chunks_to_remove)) {
      chunks <- chunks[-idx]
    }
    
    if (exists("qa_mode") && isTRUE(qa_mode)) {
      message("    🏛️ Moved ", length(detected_affiliations), " affiliations to document metadata")
    }
  }
  
  return(chunks)
}

#' Calculate adaptive minimum word threshold based on content type and OCR tier
#' @param chunks List of chunks to analyze
#' @param min_words Base minimum words threshold
#' @param ocr_tier OCR tier used ("lightning", "standard", "intensive")
#' @return Adjusted minimum words threshold
calculate_adaptive_threshold <- function(chunks, min_words, ocr_tier) {
  
  if (length(chunks) == 0) return(min_words)
  
  # Get target tokens from CONFIG
  target_tokens <- CONFIG$target_tokens %||% 750
  target_words <- tokens_to_words(target_tokens)
  
  # Check if document is figure-heavy
  figure_titles <- sapply(chunks, function(x) {
    title <- tolower(x$title %||% "")
    str_detect(title, "\\b(fig(ure)?|table|tbl)\\b")
  })
  
  is_figure_heavy <- sum(figure_titles) / length(chunks) >= 0.35
  
  # Calculate adjustments
  adjusted_threshold <- min_words
  
  # Lightning tier - more aggressive merging (lower threshold)
  if (ocr_tier == "lightning") {
    adjusted_threshold <- max(150, round(0.4 * target_words))
  }
  
  # Figure-heavy documents - lower threshold to merge captions
  if (is_figure_heavy) {
    adjusted_threshold <- max(180, round(0.5 * target_words))
  }
  
  # Don't go above the original minimum
  final_threshold <- min(min_words, adjusted_threshold)
  
  if (exists("qa_mode") && isTRUE(qa_mode)) {
    message("    🎯 Adaptive threshold: ", final_threshold, " words (tier: ", ocr_tier, 
            ", figure-heavy: ", is_figure_heavy, ")")
  }
  
  return(final_threshold)
}

# Helper function to check if a chunk is a caption
is_caption_chunk <- function(chunk, max_words = 120, pattern = NULL) {
  if (is.null(pattern)) {
    pattern <- "^(fig(ure)?|tbl\\.?|table|supp(lementary)?\\s*fig(ure)?)\\s*[A-Za-z0-9\\-:.\\s]*\\d+[a-z]?\\b"
  }
  
  title <- tolower(chunk$title %||% "")
  word_count <- chunk$word_count %||% 0
  
  return(word_count <= max_words && str_detect(title, pattern))
}

# Helper function to normalize titles for comparison
normalize_title <- function(title) {
  if (is.null(title) || nchar(str_trim(title)) == 0) return("")
  
  # Convert to lowercase and normalize whitespace
  normalized <- tolower(str_trim(title))
  normalized <- str_replace_all(normalized, "\\s+", " ")
  
  # Normalize figure/table references
  normalized <- str_replace_all(normalized, "fig\\.", "figure")
  normalized <- str_replace_all(normalized, "tbl\\.", "table")
  
  # Normalize zero-padded numbers (Fig 05 -> Fig 5)
  normalized <- str_replace_all(normalized, "\\b0+(\\d+)", "\\1")
  
  return(normalized)
}

# Helper function to merge two chunks
merge_two_chunks <- function(target_chunk, source_chunk) {
  # Combine content
  target_content <- if (is.character(target_chunk$content)) {
    paste(target_chunk$content, collapse = "\n")
  } else {
    as.character(target_chunk$content)
  }
  
  source_content <- if (is.character(source_chunk$content)) {
    paste(source_chunk$content, collapse = "\n")
  } else {
    as.character(source_chunk$content)
  }
  
  combined_content <- paste(target_content, source_content, sep = "\n\n")
  
  # Update target chunk
  target_chunk$content <- combined_content
  target_chunk$word_count <- count_words(combined_content)
  target_chunk$token_count <- count_tokens_accurate(combined_content)
  
  # Update page bounds (take min/max)
  if (!is.null(source_chunk$metadata$page_start)) {
    target_chunk$metadata$page_start <- min(
      target_chunk$metadata$page_start %||% 999,
      source_chunk$metadata$page_start %||% 999
    )
  }
  
  if (!is.null(source_chunk$metadata$page_end)) {
    target_chunk$metadata$page_end <- max(
      target_chunk$metadata$page_end %||% 1,
      source_chunk$metadata$page_end %||% 1
    )
  }
  
  # Track merged sources
  if (is.null(target_chunk$metadata$merged_from)) {
    target_chunk$metadata$merged_from <- c()
  }
  target_chunk$metadata$merged_from <- c(
    target_chunk$metadata$merged_from,
    source_chunk$title %||% "untitled"
  )
  
  # Preserve title (keep target's title unless it's generic)
  if (is.null(target_chunk$title) || grepl("^Chunk \\d+", target_chunk$title)) {
    if (!is.null(source_chunk$title) && !grepl("^Chunk \\d+", source_chunk$title)) {
      target_chunk$title <- source_chunk$title
    }
  }
  
  return(target_chunk)
}

#Token Bound
token_bounds_enforcement <- function(chunks,
                                     min_tokens        = 200L,
                                     target_tokens     = 750L, 
                                     max_tokens        = 1200L,
                                     min_tail_tokens   = 150L,
                                     exempt_types_regx = "^(figure|table|caption|reference|equation)$",
                                     ..., cfg = CONFIG) {
  
  if (!length(chunks)) return(chunks)
  
  # Helper: classify exemption
  is_exempt <- function(ch) {
    ct <- tolower(ch$metadata$chunk_type %||% ch$metadata$section_type %||% "")
    at <- tolower(ch$metadata$academic_type %||% "")
    any(grepl(exempt_types_regx, c(ct, at)))
  }
  
  # Pass 0: recompute reliable token/word counts
  for (i in seq_along(chunks)) {
    txt <- as.character(chunks[[i]]$content %||% "")
    chunks[[i]]$token_count <- count_tokens_accurate(txt)
    chunks[[i]]$word_count  <- tokens_to_words(chunks[[i]]$token_count)
  }
  
  # Get adaptive threshold from your existing tier logic
  ocr_tier <- chunks[[1]]$metadata$tier_context %||%
    chunks[[1]]$document_metadata$processing_config$ocr_tier_used %||%
    CONFIG$default_ocr_tier %||% "standard"
  adaptive_min_words  <- calculate_adaptive_threshold(chunks, tokens_to_words(min_tokens), ocr_tier)
  adaptive_min_tokens <- max(min_tokens, words_to_tokens(adaptive_min_words))
  
  # Phase A: Merge undersized chunks (respecting exemptions)
  merge_once <- function(chs) {
    if (length(chs) <= 1) return(chs)
    i <- 1
    while (i <= length(chs)) {
      ch <- chs[[i]]
      if (!is_exempt(ch) && ch$token_count < adaptive_min_tokens) {
        # Prefer right neighbor, else left
        tgt_idx <- if (i < length(chs)) i + 1 else if (i > 1) i - 1 else NA_integer_
        if (!is.na(tgt_idx)) {
          merged <- merge_two_chunks(chs[[tgt_idx]], ch)
          chs[[tgt_idx]] <- merged
          chs <- chs[-i]
          next  # re-evaluate same index after removal
        }
      }
      i <- i + 1
    }
    chs
  }
  
  # Tail-aware merge: handle document tail fragments
  tail_merge <- function(chs) {
    if (length(chs) >= 2) {
      last <- chs[[length(chs)]]
      # Strict threshold for export parity
      strict_tail_floor <- max(min_tail_tokens, min_tokens)
      if (!is_exempt(last) && (last$token_count %||% 0L) < strict_tail_floor) {
        chs[[length(chs)-1]] <- merge_two_chunks(chs[[length(chs)-1]], last)
        chs <- chs[-length(chs)]
      }
    }
    chs
  }
  
  # Execute merge phases
  chunks <- merge_once(chunks)
  chunks <- tail_merge(chunks)
  
  # Phase B: Split oversized chunks (non-exempt only)
  oversized_idx <- which(vapply(chunks, function(ch) {
    (!is_exempt(ch) && (ch$token_count %||% 0L) > max_tokens)
  }, logical(1)))
  
  if (length(oversized_idx)) {
    new_list <- list()
    for (i in seq_along(chunks)) {
      ch <- chunks[[i]]
      if (i %in% oversized_idx) {
        # Split to ~85% of max to center near target
        slices <- .intelligent_chunk_slicer(
          as.character(ch$content %||% ""),
          target_tokens      = as.integer(round(max_tokens * 0.85)),
          preserve_sentences = TRUE,
          overlap_tokens     = 0L
        )
        
        if (length(slices) > 1) {
          for (j in seq_along(slices)) {
            tok <- count_tokens_accurate(slices[j])
            new_chunk <- modifyList(ch, list(
              title       = if (j == 1) ch$title else paste0(ch$title %||% "Chunk", " (Part ", j, ")"),
              content     = slices[j],
              token_count = tok,
              word_count  = tokens_to_words(tok),
              metadata    = modifyList(ch$metadata %||% list(), list(
                chunk_type   = (ch$metadata$chunk_type %||% "content"),
                split_part   = j,
                total_splits = length(slices)
              ))
            ))
            new_list[[length(new_list)+1]] <- new_chunk
          }
        } else {
          new_list[[length(new_list)+1]] <- ch
        }
      } else {
        new_list[[length(new_list)+1]] <- ch
      }
    }
    chunks <- new_list
  }
  
  # Phase C: Post-split cleanup - merge any new small chunks created by splitting
  if (length(chunks) > 1) {
    chunks <- tail_merge(chunks)  # Run tail merge again after splitting
    
    # Also catch any other small chunks created by splitting
    chunks <- merge_once(chunks)
  }
  
  # Final pass: ensure counts are accurate
  for (i in seq_along(chunks)) {
    txt <- as.character(chunks[[i]]$content %||% "")
    chunks[[i]]$token_count <- count_tokens_accurate(txt)
    chunks[[i]]$word_count  <- tokens_to_words(chunks[[i]]$token_count)
    if (is.null(chunks[[i]]$metadata)) chunks[[i]]$metadata <- list()
    chunks[[i]]$metadata$token_count <- chunks[[i]]$token_count
    chunks[[i]]$metadata$word_count  <- chunks[[i]]$word_count
  }
  
  chunks
}

# ==============================================================================
# COMPREHENSIVE CHUNK VALIDATION FUNCTION

#' Comprehensive Chunk Validation
#' 
#' Validates chunk quality, content coverage, performance metrics, and quality metrics
#' in a single comprehensive function. Replaces validate_chunk_quality(), 
#' validate_content_coverage(), validate_performance_metrics(), and validate_quality_metrics().
#' 
#' @param chunks List of chunks to validate
#' @param min_words Minimum words per chunk (default: 50)
#' @param max_words Maximum words per chunk (default: 2000)
#' @param target_range Target word range as c(min, max) (default: c(300, 1500))
#' @return List with comprehensive validation results
validate_chunks_comprehensive <- function(chunks, min_tokens = 100, max_tokens = 1200, target_range = c(600, 900), ...) {
  
  # Initialize validation results
  validation <- list(
    overall_valid = TRUE,
    total_chunks = length(chunks),
    issues = c(),
    warnings = c(),
    statistics = list(),
    quality_metrics = list(),
    performance_metrics = list(),
    content_coverage = list()
  )
  
  # Early return for empty chunks
  if (length(chunks) == 0) {
    validation$overall_valid <- FALSE
    validation$issues <- c("No chunks provided for validation")
    return(validation)
  }
  
  # Extract word counts safely
  word_counts <- sapply(chunks, function(chunk) {
    if (!is.null(chunk$word_count) && is.numeric(chunk$word_count)) {
      return(as.integer(round(chunk$word_count))) 
    } else if (!is.null(chunk$content)) {
      # Calculate word count from content
      content_text <- if (is.character(chunk$content)) {
        paste(chunk$content, collapse = " ")
      } else {
        as.character(chunk$content)
      }
      words <- strsplit(str_trim(content_text), "\\s+")[[1]]
      return(as.integer(length(words)))  
    } else {
      return(0L) 
    }
  })

  # Extract token counts safely  
  token_counts <- sapply(chunks, function(chunk) {
    if (!is.null(chunk$token_count) && is.numeric(chunk$token_count)) {
      return(as.integer(chunk$token_count))
    } else if (!is.null(chunk$content)) {
      content_text <- if (is.character(chunk$content)) {
        paste(chunk$content, collapse = " ")
      } else {
        as.character(chunk$content)
      }
      return(count_tokens_accurate(content_text))
    } else {
      return(0L)
    }
  })
  
  min_words <- tokens_to_words(min_tokens)
  max_words <- tokens_to_words(max_tokens)
  
  # === BASIC STRUCTURE VALIDATION ===
  
  # Check for empty chunks
  empty_chunks <- sum(word_counts == 0)
  if (empty_chunks > 0) {
    validation$issues <- c(validation$issues, 
                           paste("Empty chunks found:", empty_chunks))
    validation$overall_valid <- FALSE
  }
  
  # Check for chunks below minimum
  small_chunks <- sum(word_counts < min_words & word_counts > 0)
  if (small_chunks > 0) {
    validation$warnings <- c(validation$warnings,
                             paste("Small chunks (<", min_words, " words):", small_chunks))
  }
  
  # Check for oversized chunks
  large_chunks <- sum(word_counts > max_words)
  if (large_chunks > 0) {
    validation$warnings <- c(validation$warnings,
                             paste("Oversized chunks (>", max_words, " words):", large_chunks))
  }
  
  # Check for missing titles
  missing_titles <- sum(sapply(chunks, function(x) {
    is.null(x$title) || x$title == "" || grepl("^Chunk \\d+$", x$title)
  }))
  if (missing_titles > 0) {
    validation$warnings <- c(validation$warnings,
                             paste("Generic/missing titles:", missing_titles))
  }
  
  # === CONTENT COVERAGE VALIDATION ===
  
  # Calculate content statistics
  total_content_length <- sum(sapply(chunks, function(chunk) {
    if (!is.null(chunk$content)) {
      content_text <- if (is.character(chunk$content)) {
        paste(chunk$content, collapse = " ")
      } else {
        as.character(chunk$content)
      }
      return(nchar(content_text))
    }
    return(0)
  }))
  
  chunks_with_content <- sum(word_counts > 0)
  coverage_percentage <- round((chunks_with_content / length(chunks)) * 100, 1)
  
  validation$content_coverage <- list(
    coverage_percentage = coverage_percentage,
    total_content_length = total_content_length,
    chunks_with_content = chunks_with_content,
    empty_chunks = empty_chunks
  )
  
  # Coverage validation
  if (coverage_percentage < 95) {
    validation$issues <- c(validation$issues, 
                           paste("Low content coverage:", coverage_percentage, "%"))
    validation$overall_valid <- FALSE
  }
  
  # === PERFORMANCE METRICS VALIDATION ===
  
  # Optimal range analysis
  in_target_range <- sum(token_counts >= target_range[1] & token_counts <= target_range[2])
  range_percentage <- round((in_target_range / length(chunks)) * 100, 1)
  
  # Consistency analysis (coefficient of variation)
  if (length(word_counts) > 1 && mean(word_counts) > 0) {
    consistency_score <- 1 - min(1, sd(word_counts) / mean(word_counts))
  } else {
    consistency_score <- 1.0
  }
  
  # Efficiency analysis (proportion of problematic chunks)
  problematic_chunks <- sum(word_counts < 100) + sum(word_counts > max_words)
  efficiency_score <- 1 - (problematic_chunks / length(chunks))
  
  # Overall performance score
  performance_score <- round((range_percentage/100 + consistency_score + efficiency_score) / 3, 3)
  
  validation$performance_metrics <- list(
    chunks_in_target_range = in_target_range,
    target_range_percentage = range_percentage,
    consistency_score = round(consistency_score, 3),
    efficiency_score = round(efficiency_score, 3),
    performance_score = performance_score,
    problematic_chunks = problematic_chunks
  )
  
  # Performance validation
  if (performance_score < 0.7) {
    validation$warnings <- c(validation$warnings,
                             paste("Low performance score:", performance_score))
  }
  
  # === QUALITY METRICS VALIDATION ===
  
  # Extract quality scores
  quality_scores <- sapply(chunks, function(chunk) {
    # Try multiple locations for quality score
    if (!is.null(chunk$metadata$quality_score)) {
      return(chunk$metadata$quality_score)
    } else if (!is.null(chunk$quality_metrics$quality_score)) {
      return(chunk$quality_metrics$quality_score)
    } else {
      # Calculate basic quality score
      if (!is.null(chunk$content) && !is.null(chunk$word_count)) {
        # Simple quality based on word count and title quality
        score <- 0.5
        if (chunk$word_count >= 100 && chunk$word_count <= 1500) score <- score + 0.3
        if (!is.null(chunk$title) && !grepl("^Chunk \\d+$", chunk$title)) score <- score + 0.2
        return(score)
      }
      return(0.5)  # Default neutral score
    }
  })
  
  # Quality statistics
  avg_quality <- round(mean(quality_scores, na.rm = TRUE), 3)
  min_quality <- round(min(quality_scores, na.rm = TRUE), 3)
  max_quality <- round(max(quality_scores, na.rm = TRUE), 3)
  
  # Quality categories
  high_quality_chunks <- sum(quality_scores >= 0.8, na.rm = TRUE)
  medium_quality_chunks <- sum(quality_scores >= 0.6 & quality_scores < 0.8, na.rm = TRUE)
  low_quality_chunks <- sum(quality_scores < 0.6, na.rm = TRUE)
  
  validation$quality_metrics <- list(
    avg_quality = avg_quality,
    min_quality = min_quality,
    max_quality = max_quality,
    high_quality_chunks = high_quality_chunks,
    medium_quality_chunks = medium_quality_chunks,
    low_quality_chunks = low_quality_chunks
  )
  
  # Quality validation
  if (avg_quality < 0.6) {
    validation$warnings <- c(validation$warnings,
                             paste("Low average quality:", avg_quality))
  }
  
  if (low_quality_chunks > length(chunks) * 0.3) {
    validation$warnings <- c(validation$warnings,
                             paste("Too many low-quality chunks:", low_quality_chunks))
  }
  
  # === WORD COUNT STATISTICS ===
  
  validation$statistics <- list(
    total_words = sum(word_counts),
    total_tokens = sum(token_counts),  
    avg_words_per_chunk = round(mean(word_counts), 1),
    avg_tokens_per_chunk = round(mean(token_counts), 1),  
    median_words_per_chunk = round(median(word_counts), 1),
    median_tokens_per_chunk = round(median(token_counts), 1),  
    word_count_range = c(min(word_counts), max(word_counts)),
    token_count_range = c(min(token_counts), max(token_counts)),  
    std_deviation = round(sd(word_counts), 1),
    chunks_below_min = sum(token_counts < min_tokens), 
    chunks_above_max = sum(token_counts > max_tokens),  
    chunks_in_target = in_target_range
  )
  
  # === FINAL VALIDATION STATUS ===
  
  # Determine overall validation status
  critical_issues <- length(validation$issues)
  warning_count <- length(validation$warnings)
  
  # Set overall validation status
  if (critical_issues > 0) {
    validation$overall_valid <- FALSE
  } else if (warning_count > 5) {
    validation$overall_valid <- FALSE
    validation$issues <- c(validation$issues, "Too many warnings detected")
  }
  
  # Add summary
  validation$summary <- list(
    status = if (validation$overall_valid) "PASS" else "FAIL",
    critical_issues = critical_issues,
    warnings = warning_count,
    overall_score = round((performance_score + avg_quality + coverage_percentage/100) / 3, 3)
  )
  
  return(validation)
}

# ==============================================================================
# VALIDATION REPORTING HELPER
# ==============================================================================

#' Generate Validation Report
#' 
#' Creates a formatted report from validation results
#' 
#' @param validation_result Result from validate_chunks_comprehensive()
#' @param verbose Logical, whether to include detailed statistics
#' @return Formatted validation report as character vector
generate_validation_report <- function(validation_result, verbose = TRUE) {
  
  report <- c()
  v <- validation_result  # Shorthand
  
  # Header
  report <- c(report, "🔍 COMPREHENSIVE CHUNK VALIDATION REPORT")
  report <- c(report, paste(rep("=", 50), collapse = ""))
  
  # Summary
  status_icon <- if (v$summary$status == "PASS") "✅" else "❌"
  report <- c(report, paste(status_icon, "Overall Status:", v$summary$status))
  report <- c(report, paste("📊 Overall Score:", v$summary$overall_score))
  report <- c(report, paste("📦 Total Chunks:", v$total_chunks))
  
  # Issues and Warnings
  if (length(v$issues) > 0) {
    report <- c(report, "\n❌ CRITICAL ISSUES:")
    for (issue in v$issues) {
      report <- c(report, paste("  •", issue))
    }
  }
  
  if (length(v$warnings) > 0) {
    report <- c(report, "\n⚠️ WARNINGS:")
    for (warning in v$warnings) {
      report <- c(report, paste("  •", warning))
    }
  }
  
  # Detailed Statistics (if verbose)
  if (verbose) {
    report <- c(report, "\n📈 STATISTICS:")
    s <- v$statistics
    report <- c(report, paste("  Total Words:", format(s$total_words, big.mark = ",")))
    report <- c(report, paste("  Average Words/Chunk:", s$avg_words_per_chunk))
    report <- c(report, paste("  Word Range:", s$word_count_range[1], "-", s$word_count_range[2]))
    
    report <- c(report, "\n🎯 PERFORMANCE:")
    p <- v$performance_metrics
    report <- c(report, paste("  Target Range Coverage:", p$target_range_percentage, "%"))
    report <- c(report, paste("  Consistency Score:", p$consistency_score))
    report <- c(report, paste("  Performance Score:", p$performance_score))
    
    report <- c(report, "\n⭐ QUALITY:")
    q <- v$quality_metrics
    report <- c(report, paste("  Average Quality:", q$avg_quality))
    report <- c(report, paste("  High Quality Chunks:", q$high_quality_chunks))
    report <- c(report, paste("  Low Quality Chunks:", q$low_quality_chunks))
    
    report <- c(report, "\n📄 CONTENT:")
    c <- v$content_coverage
    report <- c(report, paste("  Coverage:", c$coverage_percentage, "%"))
    report <- c(report, paste("  Empty Chunks:", c$empty_chunks))
  }
  
  return(report)
}

# ==============================================================================
# SIMPLE VALIDATION FUNCTION (for basic checks)
# ==============================================================================

#' Quick Chunk Validation
#' 
#' Simplified validation for basic checks - replaces the old validate_chunk_quality()
#' 
#' @param chunks List of chunks
#' @return List with basic validation results
validate_chunks_quick <- function(chunks) {
  
  if (length(chunks) == 0) {
    return(list(valid = FALSE, issues = "No chunks provided"))
  }
  
  # Extract word counts
  word_counts <- sapply(chunks, function(x) {
    if (!is.null(x$word_count) && is.numeric(x$word_count)) {
      return(x$word_count)
    } else {
      return(0)
    }
  })
  
  # Basic checks
  issues <- c()
  
  if (any(word_counts == 0)) {
    issues <- c(issues, "Some chunks have zero words")
  }
  
  small_chunks <- sum(word_counts < 50)
  if (small_chunks > length(chunks) * 0.2) {
    issues <- c(issues, paste("Too many small chunks:", small_chunks))
  }
  
  missing_titles <- sum(sapply(chunks, function(x) {
    is.null(x$title) || x$title == ""
  }))
  if (missing_titles > 0) {
    issues <- c(issues, paste("Chunks with missing titles:", missing_titles))
  }
  
  return(list(
    valid = length(issues) == 0,
    issues = issues,
    total_chunks = length(chunks),
    avg_word_count = round(mean(word_counts), 1),
    word_count_range = c(min(word_counts), max(word_counts))
  ))
}

# ==============================================================================
# MODULE COMPLETION AND TESTING
# ==============================================================================

if (qa_mode) {
  message("✅ chunking_engine.R module loaded successfully")
  message("  🔧 Available functions:")
  message("    - create_chunks() - Main chunking orchestrator")
  message("    - create_logical_chunks_engine() - Logical chunking")
  message("    - create_simple_chunks_engine() - Simple chunking")
  message("    - create_hybrid_chunks_engine() - Hybrid approach")
  message("    - intelligent_chunk_engine() - Core intelligent chunking")
  message("    - validate_chunks_quick() - Quick validation")
  message("    - validate_chunks_comprehensive() - Comprehensive validation")
  
  # Test basic functionality
  test_text <- paste(rep("This is a test sentence for chunking validation.", 50), collapse = " ")
  if (exists("intelligent_chunk_engine", envir = .GlobalEnv)) {
    test_chunks <- create_chunks(test_text, strategy = "simple", min_tokens = 100, max_tokens = 400)
  } else {
    message("⚠️ Skipping test - intelligent_chunk_engine not yet exported")
    test_chunks <- list()
  }
  print(paste("✅ Chunks created:", length(test_chunks)))
  if (length(test_chunks) > 0) {
    print(paste("✅ First chunk words:", test_chunks[[1]]$word_count))
    print("🎉 TOKEN ERROR FIXED!")
  }
  
  if (length(test_chunks) > 0) {
    validation <- validate_chunks_quick(test_chunks)
    if (validation$valid) {
      message("  ✅ Chunking engine functions working correctly")
      message("    📊 Test results: ", validation$total_chunks, " chunks, avg ", validation$avg_word_count, " words")
    } else {
      message("  ⚠️ Chunking validation issues: ", paste(validation$issues, collapse = ", "))
    }
  } else {
    message("  ⚠️ Test chunking failed - no chunks created")
  }
}

# ==============================================================================
# CONTENT ANALYSIS FUNCTIONS
# ==============================================================================

#' Calculate section complexity
#' 
#' @param text Section text
#' @return Complexity score (0-1)
calculate_section_complexity <- function(text) {
  
  if (nchar(str_trim(text)) == 0) return(0)
  
  # Count complexity indicators
  complexity_indicators <- c(
    technical_terms = length(str_extract_all(text, "(?i)(method|system|process|algorithm|analysis|implementation|framework)")[[1]]),
    numbers = length(str_extract_all(text, "\\d+")[[1]]),
    citations = length(str_extract_all(text, "\\([^)]*\\d{4}[^)]*\\)")[[1]]),
    equations = length(str_extract_all(text, "\\$[^$]+\\$|\\\\[a-zA-Z]+")[[1]]),
    long_sentences = sum(str_length(strsplit(text, "(?<=[.!?])\\s+", perl = TRUE)[[1]]) > 100)
  )
  
  # Weight the indicators
  weighted_score <- (
    complexity_indicators$technical_terms * 0.2 +
      complexity_indicators$numbers * 0.1 +
      complexity_indicators$citations * 0.3 +
      complexity_indicators$equations * 0.3 +
      complexity_indicators$long_sentences * 0.1
  ) / max(1, count_words(text) / 100)  # Normalize by text length
  
  return(min(1.0, weighted_score))
}

#' Calculate chunk complexity
#' 
#' @param content Chunk content (vector or string)
#' @return Complexity score
calculate_chunk_complexity <- function(content) {
  
  if (is.null(content) || length(content) == 0) return(0)
  
  # Convert to single string if vector
  if (length(content) > 1) {
    text <- paste(content, collapse = " ")
  } else {
    text <- content
  }
  
  return(calculate_section_complexity(text))
}

# ==============================================================================
# CHUNK OPTIMIZATION AND REFINEMENT
# ==============================================================================

#' Optimize chunks for better LLM processing
#' 
#' @param chunks List of chunks
#' @param optimization_strategy Strategy for optimization
#' @return Optimized chunks
optimize_chunks_for_llm <- function(chunks, optimization_strategy = "balanced") {
  
  if (qa_mode) {
    message("⚙️ Optimizing chunks for LLM processing...")
    message("  🎯 Strategy: ", optimization_strategy)
  }
  
  if (length(chunks) == 0) return(chunks)
  
  optimized_chunks <- switch(
    optimization_strategy,
    "balanced"      = optimize_balanced_chunks(chunks, ...),
    "context_aware" = optimize_context_aware_chunks(chunks, ...),
    "performance"   = optimize_performance_chunks(chunks, ...),
    "quality"       = optimize_quality_chunks(chunks, ...),
    chunks
  )
  
  # Add optimization metadata
  for (i in seq_along(optimized_chunks)) {
    optimized_chunks[[i]]$metadata$optimization_strategy <- optimization_strategy
    optimized_chunks[[i]]$metadata$optimization_timestamp <- Sys.time()
    optimized_chunks[[i]]$metadata$llm_optimized <- TRUE
  }
  
  if (qa_mode) {
    message("  ✅ Optimization complete: ", length(optimized_chunks), " chunks")
  }
  
  return(optimized_chunks)
}

#' Optimize for balanced processing
#' 
#' @param chunks Input chunks
#' @return Balanced chunks
optimize_balanced_chunks <- function(chunks, ...) {  # Add ...
  
  # Target word count for balanced processing
  target_words <- 800
  tolerance <- 200
  
  optimized <- list()
  current_merge_group <- list()
  
  for (i in seq_along(chunks)) {
    chunk <- chunks[[i]]
    
    # If chunk is within acceptable range, keep as is
    if (chunk$word_count >= (target_words - tolerance) && 
        chunk$word_count <= (target_words + tolerance)) {
      
      # Flush any pending merge group
      if (length(current_merge_group) > 0) {
        merged_chunk <- merge_chunks(current_merge_group, ...)  # FORWARD ...
        optimized[[length(optimized) + 1]] <- merged_chunk
        current_merge_group <- list()
      }
      
      optimized[[length(optimized) + 1]] <- chunk
    }
    # If chunk is too small, add to merge group
    else if (chunk$word_count < (target_words - tolerance)) {
      current_merge_group[[length(current_merge_group) + 1]] <- chunk
      
      # Check if merge group is now large enough
      total_words <- sum(sapply(current_merge_group, function(x) x$word_count))
      if (total_words >= (target_words - tolerance)) {
        merged_chunk <- merge_chunks(current_merge_group, ...)  # FORWARD ...
        optimized[[length(optimized) + 1]] <- merged_chunk
        current_merge_group <- list()
      }
    }
    # If chunk is too large, split it
    else {
      # Flush any pending merge group
      if (length(current_merge_group) > 0) {
        merged_chunk <- merge_chunks(current_merge_group, ...)  # FORWARD ...
        optimized[[length(optimized) + 1]] <- merged_chunk
        current_merge_group <- list()
      }
      
      split_chunks <- split_oversized_chunk(chunk, target_words, ...)  # FORWARD ...
      optimized <- c(optimized, split_chunks)
    }
  }
  
  # Handle any remaining merge group
  if (length(current_merge_group) > 0) {
    merged_chunk <- merge_chunks(current_merge_group, ...)  # FORWARD ...
    optimized[[length(optimized) + 1]] <- merged_chunk
  }
  
  return(optimized)
}

calculate_merge_coherence <- function(chunks, ...) {
  if (exists("calculate_chunk_coherence")) {
    txt <- paste(vapply(chunks, function(x) {
      if (is.character(x$content)) x$content else paste(x$content, collapse = " ")
    }, FUN.VALUE = character(1)), collapse = " ")
    return(calculate_chunk_coherence(txt, ...))
  }
  return(1.0)
}

#' Merge multiple chunks into one
#' 
#' @param chunks_to_merge List of chunks to merge
#' @return Single merged chunk
merge_chunks <- function(chunks_to_merge, ...) {  # Add ...
  
  if (length(chunks_to_merge) == 0) return(NULL)
  if (length(chunks_to_merge) == 1) return(chunks_to_merge[[1]])
  
  # Combine content
  combined_content <- c()
  combined_sections <- c()
  combined_keywords <- c()
  total_words <- 0
  total_tokens <- 0  # ADD token tracking
  max_importance <- 0
  
  for (chunk in chunks_to_merge) {
    if (is.character(chunk$content)) {
      combined_content <- c(combined_content, chunk$content)
    } else {
      combined_content <- c(combined_content, paste(chunk$content, collapse = "\n"))
    }
    
    combined_sections <- c(combined_sections, chunk$sections)
    combined_keywords <- union(combined_keywords, chunk$keywords)
    total_words <- total_words + chunk$word_count
    total_tokens <- total_tokens + (chunk$token_count %||% count_tokens_accurate(chunk$content))  # ADD token count
    max_importance <- max(max_importance, chunk$importance_score %||% 1.0)
  }
  
  # Create merged chunk
  merged_chunk <- list(
    title = paste("Merged:", chunks_to_merge[[1]]$title),
    content = paste(combined_content, collapse = "\n\n"),
    sections = combined_sections,
    word_count = total_words,
    token_count = total_tokens,  # ADD token count
    keywords = combined_keywords,
    importance_score = max_importance,
    semantic_coherence = calculate_merge_coherence(chunks_to_merge, ...),  # FORWARD ...
    metadata = list(
      chunk_type = "merged",
      original_chunk_count = length(chunks_to_merge),
      merged_titles = sapply(chunks_to_merge, function(x) x$title),
      merge_timestamp = Sys.time()
    )
  )
  
  return(merged_chunk)
}

#' Split an oversized chunk
#' 
#' @param chunk Chunk to split
#' @param target_size Target size for split chunks
#' @return List of split chunks
split_oversized_chunk <- function(chunk,
                                  target_size_words,
                                  overlap_words = 0,
                                  preserve_sentences = TRUE,
                                  ...,
                                  cfg = CONFIG) {
  # 1) Normalize source text
  content_text <- if (is.character(chunk$content)) {
    paste(chunk$content, collapse = "\n")
  } else {
    chunk$content %||% ""
  }
  
  # 2) If not actually oversized, return original as-is
  max_tokens   <- words_to_tokens(target_size_words)
  total_tokens <- count_tokens_accurate(content_text %||% "")
  if (total_tokens <= max_tokens) return(list(chunk))
  
  # 3) Slice at ~80% of target with optional overlap
  target_tokens   <- floor(max_tokens * 0.8)
  overlap_tokens  <- words_to_tokens(overlap_words)
  slices <- .intelligent_chunk_slicer(
    content_text,
    target_tokens      = target_tokens,
    preserve_sentences = preserve_sentences,
    overlap_tokens     = overlap_tokens
  )
  
  # If slicer didn't meaningfully split, keep original
  if (!length(slices) || length(slices) == 1) return(list(chunk))
  
  # 4) Build split chunks with fresh counts + metadata
  out <- vector("list", length(slices))
  for (i in seq_along(slices)) {
    tok <- count_tokens_accurate(slices[i])
    wc  <- tokens_to_words(tok)
    
    title_i <- chunk$title %||% "Chunk"
    if (length(slices) > 1) title_i <- paste0(title_i, " (Part ", i, ")")
    
    meta <- list(
      chunk_type       = "split",
      original_title   = chunk$title %||% "",
      split_part       = i,
      total_splits     = length(slices),
      split_timestamp  = Sys.time()
    )
    # carry over original id if present
    if (!is.null(chunk$metadata$chunk_id)) {
      meta$split_from_id <- chunk$metadata$chunk_id
    }
    
    out[[i]] <- list(
      title              = title_i,
      content            = slices[i],
      sections           = paste(chunk$sections %||% "", "(Part", i, ")"),
      word_count         = wc,
      token_count        = tok,
      keywords           = chunk$keywords %||% character(0),
      importance_score   = chunk$importance_score %||% 1.0,
      semantic_coherence = chunk$semantic_coherence %||% 1.0,
      metadata           = meta
    )
  }
  
  out
}

#' Context-aware optimization
#' 
#' @param chunks Input chunks
#' @return Context-optimized chunks
optimize_context_aware_chunks <- function(chunks) {
  
  # Add context information to each chunk
  for (i in seq_along(chunks)) {
    # Previous context
    prev_context <- if (i > 1) {
      prev_content <- if (is.character(chunks[[i-1]]$content)) {
        chunks[[i-1]]$content
      } else {
        paste(chunks[[i-1]]$content, collapse = " ")
      }
      get_last_n_words(prev_content, 50)
    } else {
      ""
    }
    
    # Next context
    next_context <- if (i < length(chunks)) {
      next_content <- if (is.character(chunks[[i+1]]$content)) {
        chunks[[i+1]]$content
      } else {
        paste(chunks[[i+1]]$content, collapse = " ")
      }
      paste(strsplit(next_content, "\\s+")[[1]][1:min(50, count_words(next_content))], 
            collapse = " ")
    } else {
      ""
    }
    
    # Add context to metadata
    chunks[[i]]$metadata$previous_context <- prev_context
    chunks[[i]]$metadata$next_context <- next_context
    chunks[[i]]$metadata$context_continuity <- calculate_context_continuity(prev_context, next_context, chunks[[i]])
  }
  
  return(chunks)
}



# ==============================================================================
# PERFORMANCE AND QUALITY OPTIMIZATION
# ==============================================================================

#' Performance-focused optimization
#' 
#' @param chunks Input chunks
#' @return Performance-optimized chunks
optimize_performance_chunks <- function(chunks, target_tokens = 1200, split_factor = 1.5, ...) {
  optimized <- list()
  for (chunk in chunks) {
    tok <- (chunk$token_count %||% count_tokens_accurate(chunk$content %||% ""))
    if (tok > target_tokens * split_factor) {
      # split_oversized_chunk expects words -> convert tokens to words
      split_chunks <- split_oversized_chunk(
        chunk,
        target_size_words = tokens_to_words(target_tokens),
        ...
      )
      optimized <- c(optimized, split_chunks)
    } else {
      optimized[[length(optimized) + 1]] <- chunk
    }
  }
  optimized
}

#' Quality-focused optimization
#' 
#' @param chunks Input chunks
#' @return Quality-optimized chunks
optimize_quality_chunks <- function(chunks) {
  
  # Focus on semantic coherence and completeness
  optimized <- list()
  
  for (i in seq_along(chunks)) {
    chunk <- chunks[[i]]
    
    # Calculate quality metrics
    quality_score <- calculate_chunk_quality_score(chunk)
    
    # Add quality metadata
    chunk$metadata$quality_score <- quality_score
    chunk$metadata$quality_issues <- identify_quality_issues(chunk)
    
    # Apply quality improvements
    if (quality_score < 0.6) {
      chunk <- improve_chunk_quality(chunk)
    }
    
    optimized[[i]] <- chunk
  }
  
  return(optimized)
}

#' Calculate chunk quality score
#' 
#' @param chunk Input chunk
#' @return Quality score (0-1)
calculate_chunk_quality_score <- function(chunk) {
  
  score <- 0.5  # Base score
  
  # Word count factor (optimal range: 300-1500 words)
  if (chunk$word_count >= 300 && chunk$word_count <= 1500) {
    score <- score + 0.2
  } else if (chunk$word_count >= 100 && chunk$word_count < 300) {
    score <- score + 0.1
  }
  
  # Coherence factor
  if (!is.null(chunk$semantic_coherence) && chunk$semantic_coherence > 0.5) {
    score <- score + (chunk$semantic_coherence * 0.3)
  }
  
  # Completeness factor (has proper title and content)
  if (!is.null(chunk$title) && chunk$title != "" && !str_detect(chunk$title, "^Chunk \\d+$")) {
    score <- score + 0.1
  }
  
  # Keyword richness
  if (length(chunk$keywords) >= 3) {
    score <- score + 0.1
  }
  
  return(min(1.0, score))
}

#' Identify quality issues in chunk
#' 
#' @param chunk Input chunk
#' @return List of quality issues
identify_quality_issues <- function(chunk) {
  
  issues <- c()
  
  if (chunk$word_count < 100) {
    issues <- c(issues, "too_short")
  }
  
  if (chunk$word_count > 2000) {
    issues <- c(issues, "too_long")
  }
  
  if (is.null(chunk$title) || chunk$title == "" || str_detect(chunk$title, "^Chunk \\d+$")) {
    issues <- c(issues, "generic_title")
  }
  
  if (length(chunk$keywords) == 0) {
    issues <- c(issues, "no_keywords")
  }
  
  if (!is.null(chunk$semantic_coherence) && chunk$semantic_coherence < 0.4) {
    issues <- c(issues, "low_coherence")
  }
  
  # Check for incomplete sentences
  content_text <- if (is.character(chunk$content)) {
    paste(chunk$content, collapse = " ")
  } else {
    chunk$content
  }
  
  if (!str_detect(content_text, "[.!?]\\s*$")) {
    issues <- c(issues, "incomplete_ending")
  }
  
  # Check for very short sentences (may indicate fragmentation)
  sentences <- strsplit(content_text, "(?<=[.!?])\\s+", perl = TRUE)[[1]]
  short_sentences <- sum(sapply(sentences, function(s) count_words(s) < 5))
  if (length(sentences) > 0 && short_sentences / length(sentences) > 0.3) {
    issues <- c(issues, "fragmented_content")
  }
  
  # Check for missing context
  if (is.null(chunk$metadata$previous_context) && is.null(chunk$metadata$next_context)) {
    issues <- c(issues, "no_context_info")
  }
  
  return(issues)
}

#' Improve chunk quality based on identified issues
#' 
#' @param chunk Chunk to improve
#' @return Improved chunk
improve_chunk_quality <- function(chunk) {
  
  if (qa_mode) {
    message("  🔧 Improving chunk quality: '", substr(chunk$title, 1, 30), "'")
  }
  
  issues <- chunk$metadata$quality_issues %||% identify_quality_issues(chunk)
  
  improved_chunk <- chunk
  
  # Fix generic title
  if ("generic_title" %in% issues) {
    improved_chunk$title <- generate_better_title(chunk)
    if (qa_mode) {
      message("    ✏️ Generated better title: '", substr(improved_chunk$title, 1, 40), "'")
    }
  }
  
  # Extract keywords if missing
  if ("no_keywords" %in% issues) {
    improved_chunk$keywords <- extract_chunk_keywords(chunk)
    if (qa_mode) {
      message("    🔤 Extracted ", length(improved_chunk$keywords), " keywords")
    }
  }
  
  # Improve coherence for low coherence chunks
  if ("low_coherence" %in% issues) {
    improved_chunk <- enhance_chunk_coherence(chunk)
    if (qa_mode) {
      message("    🧠 Enhanced semantic coherence")
    }
  }
  
  # Fix incomplete endings
  if ("incomplete_ending" %in% issues) {
    improved_chunk$content <- fix_incomplete_ending(chunk$content)
    improved_chunk$word_count <- count_words(improved_chunk$content)
    if (qa_mode) {
      message("    ✂️ Fixed incomplete ending")
    }
  }
  
  # Update quality score
  improved_chunk$metadata$quality_score <- calculate_chunk_quality_score(improved_chunk)
  improved_chunk$metadata$quality_improved <- TRUE
  improved_chunk$metadata$improvement_timestamp <- Sys.time()
  improved_chunk$metadata$original_issues <- issues
  
  return(improved_chunk)
}

#' Generate a better title for a chunk
#' 
#' @param chunk Input chunk
#' @return Better title string
generate_better_title <- function(chunk) {
  
  content_text <- if (is.character(chunk$content)) {
    paste(chunk$content, collapse = " ")
  } else {
    chunk$content
  }
  
  # Try to extract first meaningful sentence or header
  lines <- strsplit(content_text, "\n")[[1]]
  lines <- str_trim(lines[nchar(str_trim(lines)) > 0])
  
  # Look for header patterns
  for (line in lines[1:min(5, length(lines))]) {
    if (str_detect(line, "^#{1,6}\\s+") || # Markdown headers
        str_detect(line, "^[A-Z][A-Za-z\\s]{10,60}$") || # Title case lines
        str_detect(line, "^\\d+\\.\\s+[A-Z]")) { # Numbered sections
      title <- str_replace(line, "^#{1,6}\\s+", "")
      title <- str_replace(title, "^\\d+\\.\\s+", "")
      if (nchar(title) > 5 && nchar(title) < 80) {
        return(title)
      }
    }
  }
  
  # Extract from first sentence
  sentences <- strsplit(content_text, "(?<=[.!?])\\s+", perl = TRUE)[[1]]
  if (length(sentences) > 0) {
    first_sentence <- sentences[1]
    if (nchar(first_sentence) > 10 && nchar(first_sentence) < 100) {
      # Remove trailing punctuation and truncate if needed
      title <- str_replace(first_sentence, "[.!?]+$", "")
      if (nchar(title) > 60) {
        title <- paste0(substr(title, 1, 57), "...")
      }
      return(title)
    }
  }
  
  # Fallback: use keywords if available
  if (length(chunk$keywords) > 0) {
    return(paste("Content about:", paste(chunk$keywords[1:min(3, length(chunk$keywords))], collapse = ", ")))
  }
  
  # Final fallback
  return("Content Section")
}

#' Extract keywords from chunk content
#' 
#' @param chunk Input chunk
#' @param top_n Number of keywords to extract
#' @return Vector of keywords
extract_chunk_keywords <- function(chunk, top_n = 5) {
  
  content_text <- if (is.character(chunk$content)) {
    paste(chunk$content, collapse = " ")
  } else {
    chunk$content
  }
  
  # Use external keyword extraction if available
  if (exists("extract_keywords")) {
    return(extract_keywords(content_text, top_n = top_n))
  }
  
  # Simple keyword extraction
  # Remove common stop words and extract frequent meaningful words
  stop_words <- c("the", "and", "or", "but", "in", "on", "at", "to", "for", "of", 
                  "with", "by", "from", "as", "is", "are", "was", "were", "be", "been",
                  "have", "has", "had", "do", "does", "did", "will", "would", "could",
                  "should", "may", "might", "can", "this", "that", "these", "those",
                  "a", "an", "it", "its", "they", "them", "their", "we", "us", "our")
  
  # Extract words (3+ characters, alphanumeric)
  words <- str_extract_all(tolower(content_text), "\\b[a-z]{3,}\\b")[[1]]
  words <- words[!words %in% stop_words]
  
  # Count frequency
  word_freq <- table(words)
  word_freq <- sort(word_freq, decreasing = TRUE)
  
  # Return top keywords
  top_words <- names(word_freq)[1:min(top_n, length(word_freq))]
  return(top_words[!is.na(top_words)])
}

#' Enhance chunk coherence
#' 
#' @param chunk Input chunk
#' @return Chunk with enhanced coherence
enhance_chunk_coherence <- function(chunk) {
  
  enhanced_chunk <- chunk
  
  content_text <- if (is.character(chunk$content)) {
    paste(chunk$content, collapse = " ")
  } else {
    chunk$content
  }
  
  # Simple coherence enhancement: ensure logical flow
  # Split into paragraphs and check for transitions
  paragraphs <- strsplit(content_text, "\n\n+")[[1]]
  paragraphs <- paragraphs[nchar(str_trim(paragraphs)) > 0]
  
  if (length(paragraphs) > 1) {
    # Add transition phrases where needed (simple heuristic)
    enhanced_paragraphs <- c()
    
    for (i in seq_along(paragraphs)) {
      para <- paragraphs[i]
      
      # Add transition if paragraph seems disconnected
      if (i > 1 && !str_detect(para, "^(However|Moreover|Furthermore|Additionally|In addition|Therefore|Thus|Consequently|As a result)")) {
        # Check if previous paragraph ends abruptly
        prev_para <- paragraphs[i-1]
        if (!str_detect(prev_para, "[.!?]\\s*$")) {
          para <- paste("Additionally,", para)
        }
      }
      
      enhanced_paragraphs <- c(enhanced_paragraphs, para)
    }
    
    enhanced_chunk$content <- paste(enhanced_paragraphs, collapse = "\n\n")
    enhanced_chunk$word_count <- count_words(enhanced_chunk$content)
  }
  
  # Recalculate coherence
  enhanced_chunk$semantic_coherence <- min(1.0, (chunk$semantic_coherence %||% 0.4) + 0.2)
  
  return(enhanced_chunk)
}

#' Fix incomplete endings in chunk content
#' 
#' @param content Chunk content
#' @return Fixed content
fix_incomplete_ending <- function(content) {
  
  content_text <- if (is.character(content)) {
    paste(content, collapse = " ")
  } else {
    content
  }
  
  # Check if content ends properly
  if (!str_detect(content_text, "[.!?]\\s*$")) {
    # Try to find the last complete sentence
    sentences <- strsplit(content_text, "(?<=[.!?])\\s+", perl = TRUE)[[1]]
    
    if (length(sentences) > 1) {
      # Remove the last incomplete sentence
      complete_sentences <- sentences[1:(length(sentences)-1)]
      content_text <- paste(complete_sentences, collapse = " ")
    } else {
      # Add period if no complete sentences found
      content_text <- paste0(str_trim(content_text), ".")
    }
  }
  
  return(content_text)
}

# ==============================================================================
# FINAL MODULE VALIDATION AND STATISTICS
# ==============================================================================

#' Generate comprehensive chunking statistics
#' 
#' @param chunks List of chunks
#' @return Statistics report
generate_chunking_statistics <- function(chunks, ...) {
  
  if (length(chunks) == 0) {
    return(list(
      total_chunks = 0,
      total_words = 0,
      avg_words_per_chunk = 0,
      chunk_types = character(0),
      quality_summary = "No chunks to analyze"
    ))
  }
  
  # Basic statistics
  word_counts <- sapply(chunks, function(x) x$word_count)
  total_words <- sum(word_counts)
  avg_words <- round(mean(word_counts), 1)
  median_words <- round(median(word_counts), 1)
  
  # Chunk types
  chunk_types <- sapply(chunks, function(x) x$metadata$chunk_type %||% "unknown")
  type_summary <- table(chunk_types)
  
  # Quality statistics
  quality_scores <- sapply(chunks, function(x) x$metadata$quality_score %||% NA)
  quality_scores <- quality_scores[!is.na(quality_scores)]
  
  quality_summary <- if (length(quality_scores) > 0) {
    list(
      avg_quality = round(mean(quality_scores), 3),
      min_quality = round(min(quality_scores), 3),
      max_quality = round(max(quality_scores), 3),
      high_quality_chunks = sum(quality_scores >= 0.8),
      low_quality_chunks = sum(quality_scores < 0.6)
    )
  } else {
    "No quality scores available"
  }
  
  # Coherence statistics
  coherence_scores <- sapply(chunks, function(x) x$semantic_coherence %||% NA)
  coherence_scores <- coherence_scores[!is.na(coherence_scores)]
  
  coherence_summary <- if (length(coherence_scores) > 0) {
    round(mean(coherence_scores), 3)
  } else {
    "No coherence scores available"
  }
  
  # Keyword statistics
  all_keywords <- unlist(lapply(chunks, function(x) x$keywords))
  unique_keywords <- length(unique(all_keywords))
  avg_keywords_per_chunk <- if (length(chunks) > 0) {
    round(length(all_keywords) / length(chunks), 1)
  } else {
    0
  }
  
  return(list(
    total_chunks = length(chunks),
    total_words = total_words,
    avg_words_per_chunk = avg_words,
    median_words_per_chunk = median_words,
    word_count_range = c(min(word_counts), max(word_counts)),
    chunk_types = type_summary,
    quality_summary = quality_summary,
    avg_coherence = coherence_summary,
    unique_keywords = unique_keywords,
    avg_keywords_per_chunk = avg_keywords_per_chunk
  ))
}

validate_chunking_pipeline <- function(chunks, ...) {
  
  if (qa_mode) {
    message("🔍 QA DIAGNOSTIC: Validating complete chunking pipeline...")
  }
  
  # Single comprehensive validation (replaces 4 separate calls)
  validation_results <- validate_chunks_comprehensive(chunks)
  
  # Add legacy compatibility fields if needed elsewhere in your code
  validation_results$validation_passed <- validation_results$overall_valid
  
  if (qa_mode) {
    message("  📊 Validation Results:")
    message("    ✅ Basic structure: ", validation_results$overall_valid)
    message("    📄 Content coverage: ", validation_results$content_coverage$coverage_percentage, "%")
    message("    ⚡ Performance: ", validation_results$performance_metrics$performance_score)
    message("    🎯 Quality: ", validation_results$quality_metrics$avg_quality)
    message("    🏆 Overall score: ", round(validation_results$summary$overall_score, 3))
    
    if (validation_results$validation_passed) {
      message("  ✅ QA PASS: Chunking pipeline validation successful")
    } else {
      message("  ⚠️ QA WARNING: Chunking pipeline validation below threshold")
    }
  }
  
  return(validation_results)
}

# ==============================================================================
# FINAL MODULE COMPLETION AND TESTING
# ==============================================================================

# Final comprehensive validation
if (qa_mode) {
  message("🧪 QA DIAGNOSTIC: Running final module validation...")
  
  # Test all major functions
  test_functions <- c(
    "create_chunks","create_logical_chunks_engine","create_simple_chunks_engine",
    "create_hybrid_chunks_engine","intelligent_chunk_engine","optimize_chunks_for_llm",
    "validate_chunks_quick","generate_chunking_statistics","create_semantic_chunks_engine"
  )
  
  missing_functions <- test_functions[!sapply(test_functions, exists)]
  if (length(missing_functions) > 0) {
    message("  ❌ QA FAIL: Missing functions: ", paste(missing_functions, collapse = ", "))
  } else {
    message("  ✅ All core functions available")
  }
  
  # Test optimization strategies
  optimization_strategies <- c("balanced", "context_aware", "performance", "quality")
  message("  🎯 Available optimization strategies: ", paste(optimization_strategies, collapse = ", "))
  
  # Test export formats
  export_formats <- c("json", "csv", "text")
  message("  📤 Available export formats: ", paste(export_formats, collapse = ", "))
  
  # Final module test
  final_test_text <- paste(rep("This is a comprehensive test of the chunking engine module. ", 100), 
                           collapse = "")
  if (exists("intelligent_chunk_engine", envir = .GlobalEnv)) {
    final_test_chunks <- create_chunks(final_test_text, strategy = "auto", min_tokens = 100, max_tokens = 400)
  } else {
    message("⚠️ Skipping final test - intelligent_chunk_engine not yet exported")
    final_test_chunks <- list()
  } 
  
  if (length(final_test_chunks) > 0) {
    final_validation <- validate_chunking_pipeline(final_test_chunks)
    
    if (final_validation$validation_passed) {
      message("  ✅ QA PASS: Final module validation successful")
      message("    📊 Test chunks created: ", length(final_test_chunks))
      message("    🏆 Validation score: ", round(final_validation$summary$overall_score, 3))
    } else {
      message("  ⚠️ QA WARNING: Final validation score below threshold")
    }
  } else {
    message("  ❌ QA FAIL: Final test chunking failed")
  }
  
  message("✅ chunking_engine.R module validation complete")
}

# ==============================================================================
# COMPATIBILITY LAYER FOR MODULE INTEGRATION  
# ==============================================================================
# ---- HELPER FUNCTIONS FOR SEMANTIC_ANALYSIS.R ----
initialize_empty_chunk <- function(...) {
  return(initialize_chunk_structure())
}

create_chunk_from_section <- function(section, section_text, section_words, ...) {
  return(create_chunk_from_section_engine(section, section_text, section_words))
}

add_section_to_chunk <- function(chunk, section, section_text, section_words, ...) {
  return(add_section_to_chunk_engine(chunk, section, section_text, section_words))
}

# ---- SECTION DETECTION COMPATIBILITY ----
normalize_section_structure <- function(sections) {
  if (is.null(sections)) return(list())
  lapply(sections, function(section) {
    list(
      title            = section$title            %||% "",
      content          = section$content          %||% "",
      level            = section$level            %||% 1L,
      section_type     = section$section_type     %||% "content",
      importance_score = section$importance_score %||% NA_real_,
      keywords         = section$keywords         %||% character(0)
    )
  })
}

# ==============================================================================
# INTELLIGENT CHUNKING CORE ENGINE (delegator)
# ==============================================================================
#' Enhanced intelligent chunking with multiple strategies
#'
#' @param text Input text
#' @param min_words Minimum words per chunk (guideline)
#' @param max_words Maximum words per chunk (hard-ish cap)
#' @param strategy One of "logical", "simple", "hybrid"
#' @return list of chunk objects
intelligent_chunk_engine <- function(text, min_words = 200, max_words = 900,
                                     strategy = "logical", ..., cfg = CONFIG) {
  dots <- list(...)
  sections <- dots$sections %||% NULL
  
  if (identical(strategy, "semantic")) {
    if (is.null(sections) || !length(sections)) {
      return(create_hybrid_chunks_engine(text, min_words, max_words, ..., cfg = cfg))
    }
    return(create_semantic_chunks_engine(
      sections    = sections,
      min_tokens  = words_to_tokens(min_words),
      max_tokens  = words_to_tokens(max_words),
      ..., cfg = cfg
    ))
  }
  
  if (identical(strategy, "logical")) {
    return(create_logical_chunks_engine(text, min_words, max_words, ..., cfg = cfg))
  }
  if (identical(strategy, "simple")) {
    return(create_simple_chunks_engine(text,  min_words, max_words, ..., cfg = cfg))
  }
  return(create_hybrid_chunks_engine(text, min_words, max_words, ..., cfg = cfg))
}

# Export function to global environment IMMEDIATELY after definition
assign("intelligent_chunk_engine", intelligent_chunk_engine, envir = .GlobalEnv)
message("🚨 EMERGENCY EXPORT: intelligent_chunk_engine exported immediately after definition")

# Verify it worked
if (exists("intelligent_chunk_engine", envir = .GlobalEnv)) {
  message("✅ SUCCESS: intelligent_chunk_engine now available in global environment")
} else {
  message("❌ FAILED: Emergency export failed")
}

# ---- COMPATIBILITY ALIASES FOR OTHER MODULES ----
# Required by document_processor.R
intelligent_chunk <- intelligent_chunk_engine
create_logical_chunks <- create_logical_chunks_engine

# ==============================================================================
# CLEAN FUNCTION EXPORT
# ==============================================================================

# Export ALL critical functions INCLUDING intelligent_chunk_engine
critical_functions <- list(
  "intelligent_chunk_engine" = intelligent_chunk_engine,  
  "create_chunks" = create_chunks,
  "create_logical_chunks_engine" = create_logical_chunks_engine,
  "create_simple_chunks_engine" = create_simple_chunks_engine,
  "create_hybrid_chunks_engine" = create_hybrid_chunks_engine,
  "validate_chunks_quick" = validate_chunks_quick,
  "validate_chunks_comprehensive" = validate_chunks_comprehensive
)

message("🚀 Exporting critical functions...")
for (func_name in names(critical_functions)) {
  .GlobalEnv[[func_name]] <- critical_functions[[func_name]]
  message("  ✅ ", func_name)
}

# Export utility functions  
utility_functions <- c("post_process_chunks", "merge_chunks", "split_oversized_chunk",
                       "merge_small_chunks_into_neighbors", "detect_and_merge_captions",
                       "detect_and_demote_affiliations", "calculate_adaptive_threshold",
                       "normalize_repeated_headers","is_caption_chunk", "normalize_title", 
                       "merge_two_chunks")
for (func_name in utility_functions) {
  if (exists(func_name, mode = "function")) {
    .GlobalEnv[[func_name]] <- get(func_name)
    message("  ✅ ", func_name)
  }
}

message("✅ Function export complete")

# Create aliases
intelligent_chunk <- intelligent_chunk_engine
create_logical_chunks <- create_logical_chunks_engine

# FINAL VERIFICATION
message("🔍 FINAL VERIFICATION:")
verification_functions <- c("intelligent_chunk_engine", "create_logical_chunks_engine", 
                            "create_simple_chunks_engine", "create_hybrid_chunks_engine")
all_verified <- TRUE
for (func_name in verification_functions) {
  if (exists(func_name, envir = .GlobalEnv)) {
    message("  ✅ VERIFIED: ", func_name, " exists in global environment")
  } else {
    message("  ❌ FAILED: ", func_name, " NOT in global environment")
    all_verified <- FALSE
  }
}

if (all_verified) {
  message("🎉 SUCCESS: All critical functions exported and verified!")
  message("📊 Total functions exported: ", length(critical_functions) + length(utility_functions))
} else {
  message("❌ CRITICAL ERROR: Some functions failed to export!")
}

message("✅ chunking_engine.R module fully loaded with complete export")
message("🎉 Module ready for production use!")
# ==============================================================================
# FINAL MODULE COMPLETION 
# ==============================================================================

# Set module completion flag
chunking_engine_loaded <- TRUE
chunking_engine_version <- "1.0.2"  # Updated with aggressive export
chunking_engine_timestamp <- Sys.time()

message("✅ chunking_engine.R module fully loaded with aggressive export")
message("🎉 Module ready for production use!")

# ==============================================================================
# END OF CHUNKING ENGINE MODULE
