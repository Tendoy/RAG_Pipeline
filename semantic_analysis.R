# File Name: semantic_analysis.R
# Author: John Bartos | Date: 2025-09-06
# Role: Semantic similarity and chunk coherence engine that computes text-to-text similarity, analyzes intra-chunk coherence, and builds semantic chunks with graceful degradation when optional libs are absent.
#
# Public API
# - calculate_semantic_similarity(text1, text2, method="jaccard", min_word_length=3): Returns a 0–1 similarity score using Jaccard, cosine, or overlap with basic token filtering.
# - extract_meaningful_words(text, min_length=3): Produces de-duplicated, lowercased, stop-word-filtered tokens of at least min_length.
# - get_stop_words(): Returns the built-in English stop-word list used by token filters.
# - jaccard_similarity(words1, words2): Computes |A∩B| / |A∪B| for two word sets.
# - cosine_similarity_simple(words1, words2): Computes cosine similarity over simple bag-of-words frequencies.
# - overlap_similarity(words1, words2): Computes |A∩B| / min(|A|,|B|) for two word sets.
# - calculate_advanced_semantic_similarity(text1, text2): Uses text2vec TF-IDF cosine when available, else falls back to calculate_semantic_similarity().
# - create_semantic_chunks(sections, min_words=200, max_words=1500, similarity_threshold=0.7, similarity_method="jaccard"): Builds coherent chunks from sections under size and similarity constraints.
# - calculate_chunk_coherence(content, method="pairwise_similarity"): Returns 0–1 coherence using pairwise, sliding window, or lexical cohesion strategies.
# - calculate_pairwise_coherence(content): Averages all pairwise similarities across segments.
# - calculate_sliding_window_coherence(content, window_size=2): Averages adjacent-window similarities across content.
# - calculate_lexical_cohesion(content): Scores cohesion by proportion of repeated tokens.
# - validate_semantic_parameters(min_words, max_words, threshold): Validates parameter bounds and relationships, returning TRUE/FALSE.
#
# Validation
# - semantic_config_checks (module-load): Verifies semantic_threshold∈[0,1], section_min_words<section_max_words, and section_min_words>0 (logs gated by qa_mode).
#
# Structure Builders
# - initialize_empty_chunk() (external): Creates an empty chunk accumulator.
# - add_section_to_chunk(chunk, section, section_text, section_words) (external): Appends a section to the working chunk and updates counts.
# - finalize_chunk(chunk) (external): Computes final metrics (e.g., semantic_coherence) and seals the chunk.
# - split_large_section(section, max_words) (external): Splits an oversized section into valid chunk-sized pieces.
# - create_chunk_from_section(section, section_text, section_words) (external): Starts a new chunk from a single section.
#
# Config Keys (consumed)
# - qa_mode (default TRUE): Enables QA logging.
# - semantic_threshold (default 0.75): Module-level similarity threshold sanity check.
# - semantic_chunking (default TRUE): Feature flag for chunking pathway.
# - section_min_words (default 200): Minimum words per chunk.
# - section_max_words (default 1500): Maximum words per chunk.
#
# Types
# - Section* = { title*: string, content*: string[], level?: number }
# - Chunk*   = { content*: string[], word_count*: number, semantic_coherence*: number }
# - SimilarityScore* = number ∈ [0,1]
# - CoherenceScore*  = number ∈ [0,1]
#
# Invariants / Contracts
# - All similarity and coherence scores are clamped to [0,1].
# - section_min_words > 0 and section_max_words > section_min_words.
# - create_semantic_chunks drops sub-min chunks when >1 chunk exists; the first section always initializes a chunk.
#
# Strategy Decision
# - create_semantic_chunks: Append section if within max_words and similarity≥threshold (or chunk empty); otherwise finalize current chunk and start a new one.
# - calculate_advanced_semantic_similarity: If text2vec available → TF-IDF cosine; else fall back to calculate_semantic_similarity().
#
# Error Model
# - Module load stop() on missing required libraries (stringr); advanced path warns then falls back; core functions return numeric/list results without stopping.
#
# Thread-safety
# - Pure functions with no shared mutable state (messages gated by qa_mode); safe for concurrent use.
#
# Deps
# - R packages: stringr (required); text2vec, lsa, dplyr (optional).
# - Local modules: utilities.R (count_words), chunking_engine.R (chunk builders).
#
# Example
# - sim <- calculate_semantic_similarity("Topic A text", "Topic B text", method="jaccard")
# - chunks <- create_semantic_chunks(sections, min_words=200, max_words=1500, similarity_threshold=0.7)
#
# Non-goals
# - Not an embedding service, topic model trainer, PDF parser, or persistence/config management layer.
# ================================================================================

# ---- QA DIAGNOSTIC: MODULE LOADING ----
if (!exists("qa_mode")) qa_mode <- TRUE

if (qa_mode) {
  message("🧠 Loading semantic_analysis.R module...")
}

# ---- REQUIRED LIBRARIES CHECK ----
semantic_required_libs <- c("stringr")
semantic_optional_libs <- c("text2vec", "lsa", "dplyr")

semantic_missing_required <- semantic_required_libs[!sapply(semantic_required_libs, function(x) {
  suppressWarnings(require(x, character.only = TRUE, quietly = TRUE))
})]

if (length(semantic_missing_required) > 0) {
  stop("❌ QA FAIL: Missing required libraries for semantic analysis: ", 
       paste(semantic_missing_required, collapse = ", "))
}

semantic_missing_optional <- semantic_optional_libs[!sapply(semantic_optional_libs, function(x) {
  suppressWarnings(require(x, character.only = TRUE, quietly = TRUE))
})]

if (length(semantic_missing_optional) > 0 && qa_mode) {
  message("⚠️ QA WARNING: Missing optional libraries (advanced features disabled): ", 
          paste(semantic_missing_optional, collapse = ", "))
}

# Load utilities only if not already loaded
if (!exists("LOADED_MODULES") || !"utilities" %in% LOADED_MODULES) {
  source("utilities.R")
  if (!exists("LOADED_MODULES")) LOADED_MODULES <<- character(0)
  LOADED_MODULES <<- c(LOADED_MODULES, "utilities")
}

# Load chunking_engine.R only if not already loaded
if (!exists("LOADED_MODULES") || !"chunking_engine" %in% LOADED_MODULES) {
  source("chunking_engine.R")
  if (!exists("LOADED_MODULES")) LOADED_MODULES <<- character(0)
  LOADED_MODULES <<- c(LOADED_MODULES, "chunking_engine")
}

# ---- CONFIGURATION VALIDATION ----
# Set default values if not already defined
if (!exists("semantic_threshold")) semantic_threshold <- 0.75
if (!exists("semantic_chunking")) semantic_chunking <- TRUE
if (!exists("section_min_words")) section_min_words <- 200
if (!exists("section_max_words")) section_max_words <- 1500

# Validate semantic configuration
semantic_config_checks <- list(
  "Semantic threshold valid" = semantic_threshold >= 0 && semantic_threshold <= 1,
  "Word counts logical" = section_min_words < section_max_words,
  "Min words positive" = section_min_words > 0
)

if (qa_mode) {
  for (check_name in names(semantic_config_checks)) {
    if (semantic_config_checks[[check_name]]) {
      message("  ✅ ", check_name)
    } else {
      message("  ❌ ", check_name)
    }
  }
}

# ==============================================================================
# CORE SEMANTIC SIMILARITY FUNCTIONS
# ==============================================================================

#' Calculate semantic similarity between two text strings
#' 
#' @param text1 First text string
#' @param text2 Second text string
#' @param method Similarity method: "jaccard", "cosine", "overlap"
#' @param min_word_length Minimum word length to consider
#' @return Numeric similarity score between 0 and 1
calculate_semantic_similarity <- function(text1, text2, method = "jaccard", min_word_length = 3) {
  # Input validation
  if (is.null(text1) || is.null(text2) || nchar(text1) == 0 || nchar(text2) == 0) {
    return(0)
  }
  
  # Extract meaningful words
  words1 <- extract_meaningful_words(text1, min_word_length)
  words2 <- extract_meaningful_words(text2, min_word_length)
  
  if (length(words1) == 0 || length(words2) == 0) {
    return(0)
  }
  
  # Calculate similarity based on method
  similarity <- switch(method,
                       "jaccard" = jaccard_similarity(words1, words2),
                       "cosine" = cosine_similarity_simple(words1, words2),
                       "overlap" = overlap_similarity(words1, words2),
                       jaccard_similarity(words1, words2)  # default
  )
  
  return(round(similarity, 4))
}

#' Extract meaningful words from text
#' 
#' @param text Input text string
#' @param min_length Minimum word length
#' @return Character vector of cleaned words
extract_meaningful_words <- function(text, min_length = 3) {
  if (is.null(text) || nchar(text) == 0) {
    return(character(0))
  }
  
  # Extract words and clean
  words <- str_extract_all(tolower(text), "\\b[a-z]{3,}\\b")[[1]]
  
  # Remove common stop words
  stop_words <- get_stop_words()
  words <- words[!words %in% stop_words]
  
  # Filter by minimum length
  words <- words[nchar(words) >= min_length]
  
  return(unique(words))
}

#' Get common English stop words
#' 
#' @return Character vector of stop words
get_stop_words <- function() {
  return(c("the", "and", "for", "are", "but", "not", "you", "all", "can", "had", 
           "her", "was", "one", "our", "out", "day", "get", "has", "him", "his", 
           "how", "man", "new", "now", "old", "see", "two", "who", "boy", "did", 
           "its", "let", "put", "say", "she", "too", "use", "this", "that", "with", 
           "have", "from", "they", "know", "want", "been", "good", "much", "some", 
           "time", "very", "when", "come", "here", "just", "like", "long", "make", 
           "many", "over", "such", "take", "than", "them", "well", "were", "will",
           "also", "each", "which", "their", "said", "there", "would", "what",
           "about", "could", "other", "after", "first", "never", "these", "think",
           "where", "being", "every", "great", "might", "shall", "still", "those",
           "under", "while"))
}

# ==============================================================================
# SIMILARITY CALCULATION METHODS
# ==============================================================================

#' Calculate Jaccard similarity coefficient
#' 
#' @param words1 First word vector
#' @param words2 Second word vector
#' @return Jaccard similarity score
jaccard_similarity <- function(words1, words2) {
  intersection <- length(intersect(words1, words2))
  union <- length(union(words1, words2))
  
  if (union == 0) return(0)
  return(intersection / union)
}

#' Calculate simple cosine similarity based on word frequency
#' 
#' @param words1 First word vector
#' @param words2 Second word vector
#' @return Cosine similarity score
cosine_similarity_simple <- function(words1, words2) {
  # Get all unique words
  all_words <- unique(c(words1, words2))
  
  # Create frequency vectors
  freq1 <- sapply(all_words, function(w) sum(words1 == w))
  freq2 <- sapply(all_words, function(w) sum(words2 == w))
  
  # Calculate cosine similarity
  dot_product <- sum(freq1 * freq2)
  magnitude1 <- sqrt(sum(freq1^2))
  magnitude2 <- sqrt(sum(freq2^2))
  
  if (magnitude1 == 0 || magnitude2 == 0) return(0)
  
  return(dot_product / (magnitude1 * magnitude2))
}

#' Calculate overlap similarity (normalized intersection)
#' 
#' @param words1 First word vector
#' @param words2 Second word vector
#' @return Overlap similarity score
overlap_similarity <- function(words1, words2) {
  intersection <- length(intersect(words1, words2))
  min_length <- min(length(words1), length(words2))
  
  if (min_length == 0) return(0)
  return(intersection / min_length)
}

# ==============================================================================
# ADVANCED SEMANTIC SIMILARITY (if text2vec available)
# ==============================================================================

#' Calculate advanced semantic similarity using embeddings
#' 
#' @param text1 First text string
#' @param text2 Second text string
#' @return Advanced similarity score (requires text2vec)
calculate_advanced_semantic_similarity <- function(text1, text2) {
  if (!"text2vec" %in% loadedNamespaces()) {
    warning("text2vec not available, falling back to simple similarity")
    return(calculate_semantic_similarity(text1, text2))
  }
  
  tryCatch({
    # Create vocabulary and vectorizer
    docs <- c(text1, text2)
    tokens <- word_tokenizer(docs)
    it <- itoken(tokens, progressbar = FALSE)
    vocab <- create_vocabulary(it)
    
    if (nrow(vocab) < 2) {
      return(calculate_semantic_similarity(text1, text2))
    }
    
    vectorizer <- vocab_vectorizer(vocab)
    dtm <- create_dtm(it, vectorizer)
    
    # Calculate TF-IDF
    tfidf <- TfIdf$new()
    dtm_tfidf <- fit_transform(dtm, tfidf)
    
    # Calculate cosine similarity
    if (nrow(dtm_tfidf) >= 2) {
      similarity_matrix <- sim2(dtm_tfidf[1, , drop = FALSE], 
                                dtm_tfidf[2, , drop = FALSE], 
                                method = "cosine", norm = "l2")
      return(as.numeric(similarity_matrix[1, 1]))
    } else {
      return(0)
    }
  }, error = function(e) {
    if (qa_mode) {
      message("⚠️ Advanced similarity calculation failed, using simple method: ", e$message)
    }
    return(calculate_semantic_similarity(text1, text2))
  })
}

# ==============================================================================
# SEMANTIC CHUNKING ENGINE
# ==============================================================================

#' Create semantic chunks from logical sections
#' 
#' @param sections List of detected sections
#' @param min_words Minimum words per chunk
#' @param max_words Maximum words per chunk
#' @param similarity_threshold Semantic similarity threshold
#' @param similarity_method Method for similarity calculation
#' @return List of semantic chunks
create_semantic_chunks <- function(sections, min_words = 200, max_words = 1500, 
                                   similarity_threshold = 0.7, similarity_method = "jaccard") {
  
  if (qa_mode) {
    message("🧠 Creating semantic chunks...")
    message("  📊 Input sections: ", length(sections))
    message("  🎯 Similarity threshold: ", similarity_threshold)
    message("  📏 Word range: ", min_words, "-", max_words)
  }
  
  if (length(sections) == 0) {
    if (qa_mode) message("  ⚠️ No sections provided")
    return(list())
  }
  
  semantic_chunks <- list()
  current_chunk <- initialize_empty_chunk()
  
  # Process each section
  for (i in seq_along(sections)) {
    section <- sections[[i]]
    section_text <- paste(section$content, collapse = "\n")
    section_words <- count_words(section_text)
    
    if (qa_mode && i <= 3) {  # Show details for first few sections
      message("  📄 Section ", i, ": '", substr(section$title, 1, 30), "' (", section_words, " words)")
    }
    
    # Handle oversized sections
    if (section_words > max_words) {
      # Save current chunk if it has content
      if (current_chunk$word_count > 0) {
        current_chunk <- finalize_chunk(current_chunk)
        semantic_chunks[[length(semantic_chunks) + 1]] <- current_chunk
      }
      
      # Split large section
      section_chunks <- split_large_section(section, max_words)
      semantic_chunks <- c(semantic_chunks, section_chunks)
      
      # Reset current chunk
      current_chunk <- initialize_empty_chunk()
      next
    }
    
    # Calculate semantic similarity with current chunk
    similarity <- 1.0  # First section always fits
    if (current_chunk$word_count > 0) {
      current_chunk_text <- paste(current_chunk$content, collapse = "\n")
      similarity <- calculate_semantic_similarity(current_chunk_text, section_text, 
                                                  method = similarity_method)
    }
    
    # Decision logic for chunk boundaries
    should_start_new_chunk <- (
      current_chunk$word_count > 0 && (  # Not empty AND
        (current_chunk$word_count + section_words > max_words) ||  # Would exceed max OR
          (similarity < similarity_threshold && current_chunk$word_count >= min_words)  # Low similarity AND meets min
      )
    )
    
    if (should_start_new_chunk) {
      # Finalize current chunk
      current_chunk <- finalize_chunk(current_chunk)
      semantic_chunks[[length(semantic_chunks) + 1]] <- current_chunk
      
      # Start new chunk with this section
      current_chunk <- create_chunk_from_section(section, section_text, section_words)
    } else {
      # Add section to current chunk
      current_chunk <- add_section_to_chunk(current_chunk, section, section_text, section_words)
    }
  }
  
  # Add final chunk
  if (current_chunk$word_count > 0) {
    current_chunk <- finalize_chunk(current_chunk)
    semantic_chunks[[length(semantic_chunks) + 1]] <- current_chunk
  }
  
  # Filter out chunks that are too small (unless only one chunk)
  if (length(semantic_chunks) > 1) {
    original_count <- length(semantic_chunks)
    semantic_chunks <- semantic_chunks[sapply(semantic_chunks, function(x) x$word_count >= min_words)]
    
    if (qa_mode && length(semantic_chunks) < original_count) {
      removed_count <- original_count - length(semantic_chunks)
      message("  🧹 Removed ", removed_count, " chunks below minimum word count")
    }
  }
  
  if (qa_mode) {
    message("  ✅ Created ", length(semantic_chunks), " semantic chunks")
    if (length(semantic_chunks) > 0) {
      avg_words <- round(mean(sapply(semantic_chunks, function(x) x$word_count)), 1)
      avg_coherence <- round(mean(sapply(semantic_chunks, function(x) x$semantic_coherence)), 3)
      message("  📊 Average words per chunk: ", avg_words)
      message("  🧠 Average semantic coherence: ", avg_coherence)
    }
  }
  
  return(semantic_chunks)
}

# ==============================================================================
# COHERENCE ANALYSIS
# ==============================================================================

#' Calculate semantic coherence of a chunk
#' 
#' @param content Chunk content (vector or single string)
#' @param method Coherence calculation method
#' @return Coherence score between 0 and 1
calculate_chunk_coherence <- function(content, method = "pairwise_similarity") {
  if (is.null(content) || length(content) == 0) {
    return(1.0)
  }
  
  # Convert to character vector if needed
  if (is.character(content) && length(content) == 1) {
    # Split into sentences for analysis
    sentences <- strsplit(content, "(?<=[.!?])\\s+", perl = TRUE)[[1]]
    if (length(sentences) <= 1) return(1.0)
    content <- sentences
  }
  
  if (length(content) <= 1) {
    return(1.0)
  }
  
  # Calculate coherence based on method
  coherence <- switch(method,
                      "pairwise_similarity" = calculate_pairwise_coherence(content),
                      "sliding_window" = calculate_sliding_window_coherence(content),
                      "lexical_cohesion" = calculate_lexical_cohesion(content),
                      calculate_pairwise_coherence(content)  # default
  )
  
  return(round(coherence, 3))
}

#' Calculate coherence using pairwise similarity
#' 
#' @param content Vector of text segments
#' @return Average pairwise similarity
calculate_pairwise_coherence <- function(content) {
  if (length(content) <= 1) return(1.0)
  
  similarities <- c()
  
  # Calculate similarity between all pairs
  for (i in 1:(length(content) - 1)) {
    for (j in (i + 1):length(content)) {
      sim <- calculate_semantic_similarity(content[i], content[j])
      similarities <- c(similarities, sim)
    }
  }
  
  if (length(similarities) == 0) return(1.0)
  
  return(mean(similarities))
}

#' Calculate coherence using sliding window approach
#' 
#' @param content Vector of text segments
#' @param window_size Size of sliding window
#' @return Average sliding window similarity
calculate_sliding_window_coherence <- function(content, window_size = 2) {
  if (length(content) <= 1) return(1.0)
  
  similarities <- c()
  
  # Calculate similarity between adjacent segments
  for (i in 1:(length(content) - window_size + 1)) {
    window1 <- paste(content[i:(i + window_size - 2)], collapse = " ")
    window2 <- paste(content[(i + 1):(i + window_size - 1)], collapse = " ")
    
    sim <- calculate_semantic_similarity(window1, window2)
    similarities <- c(similarities, sim)
  }
  
  if (length(similarities) == 0) return(1.0)
  
  return(mean(similarities))
}

#' Calculate lexical cohesion score
#' 
#' @param content Vector of text segments
#' @return Lexical cohesion score
calculate_lexical_cohesion <- function(content) {
  if (length(content) <= 1) return(1.0)
  
  # Extract all meaningful words
  all_words <- c()
  for (segment in content) {
    words <- extract_meaningful_words(segment)
    all_words <- c(all_words, words)
  }
  
  if (length(all_words) == 0) return(1.0)
  
  # Calculate word frequency
  word_freq <- table(all_words)
  
  # Calculate cohesion as proportion of repeated words
  repeated_words <- sum(word_freq > 1)
  total_unique_words <- length(word_freq)
  
  if (total_unique_words == 0) return(1.0)
  
  return(repeated_words / total_unique_words)
}

# ==============================================================================
# UTILITY FUNCTIONS
# ==============================================================================

#' Validate semantic analysis parameters
#' 
#' @param min_words Minimum words per chunk
#' @param max_words Maximum words per chunk  
#' @param threshold Similarity threshold
#' @return Boolean indicating if parameters are valid
validate_semantic_parameters <- function(min_words, max_words, threshold) {
  checks <- list(
    min_words > 0,
    max_words > min_words,
    threshold >= 0 && threshold <= 1
  )
  
  return(all(unlist(checks)))
}

# ==============================================================================
# MODULE COMPLETION
# ==============================================================================

if (qa_mode) {
  message("✅ semantic_analysis.R module loaded successfully")
  message("  🔧 Available functions:")
  message("    - calculate_semantic_similarity()")
  message("    - create_semantic_chunks()")
  message("    - calculate_chunk_coherence()")
  message("    - Advanced similarity (if text2vec available)")
  
  # Test basic functionality
  test_text1 <- "This is a test document about data analysis."
  test_text2 <- "This document discusses analytical methods for data."
  test_similarity <- calculate_semantic_similarity(test_text1, test_text2)
  message("  🧪 Test similarity: ", test_similarity)
  
  if (test_similarity > 0) {
    message("  ✅ Semantic analysis functions working correctly")
  } else {
    message("  ⚠️ Semantic analysis may need adjustment")
  }
}

# Export main functions to global environment if not already there
if (!exists("calculate_semantic_similarity", envir = .GlobalEnv)) {
  assign("calculate_semantic_similarity", calculate_semantic_similarity, envir = .GlobalEnv)
}
if (!exists("create_semantic_chunks", envir = .GlobalEnv)) {
  assign("create_semantic_chunks", create_semantic_chunks, envir = .GlobalEnv)
}
if (!exists("calculate_chunk_coherence", envir = .GlobalEnv)) {
  assign("calculate_chunk_coherence", calculate_chunk_coherence, envir = .GlobalEnv)
}

# ================================================================================
# End of semantic_analysis.R module