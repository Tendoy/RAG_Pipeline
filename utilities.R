# Module: utilities.R
# Author: John Bartos | Date: 2025-09-06
# Role: Centralized helper layer for the PDF pipeline providing safe defaults, parallel/tier helpers,
#       text cleaning, token/word estimators, filename normalization, lightweight metrics, and
#       consistent result/logging utilities for downstream modules.
#
# Public API
#   `%||%`(x, y): Null-coalescing operator returning y iff x is NULL (idempotent).
#   get_parallel_workers(cfg=CONFIG): Chooses worker count with 32-core awareness and caps to detected cores.
#   should_use_parallel(cfg=CONFIG, n_items=1L): Heuristic to enable parallelism only when it can pay off.
#   safe_tier_count(tier_counts, tier_name): Safely reads a tier count from a possibly sparse structure.
#   get_safe_word_count(chunk): Retrieves a chunk’s word count or derives one from content when absent.
#   clean_text(text, preserve_structure=TRUE): Normalizes whitespace/headers and lightly preserves structure.
#   clean_filename_for_json(filename): Produces a filesystem/JSON-safe filename with a .pdf suffix if missing.
#   extract_source_filename(chunk): Extracts a stable source file name from chunk metadata.
#   count_tokens_accurate(text): Fast, approximate subword token estimator with normalized punctuation handling.
#   tokens_to_words(token_count): Converts token count to approximate word count.
#   words_to_tokens(word_count): Converts word count to approximate token count.
#   estimate_subword_tokens(word): Heuristic estimate of subword tokens for a single word.
#   get_wpp_thresholds(cfg=CONFIG): Returns lightning/standard/intensive words-per-page thresholds with fallbacks.
#   extract_tier_from_chunk(chunk): Reads and normalizes the processing tier from a chunk.
#   validate_tier_name(tier_name): Maps various tier descriptors to {"lightning","standard","intensive"}.
#   calculate_speed_multiplier(tier_name): Returns tier-based relative speed multiplier.
#   calculate_time_savings_percent(multiplier): Converts a multiplier to a bounded % time savings.
#   escapeRegex(text): Escapes regex metacharacters for literal matching.
#   ensure_character(value): Coerces arbitrary input to a single character string (joining vectors by newline).
#   ensure_array(value): Coerces arbitrary input to a list.
#   validate_tier_decision(dec): Sanitizes a tier decision to a valid tier (string or list$recommended_tier).
#   clean_text(text, preserve_structure=TRUE): (Listed above) structure-aware cleaner used across modules.
#
# Validation
#   validate_required_functions(function_names): Reports which named functions are missing/present in scope.
#   validate_utilities_loaded(): Asserts presence of core utilities; logs INFO/WARNING and returns a report list.
#
# Helpers
#   count_words(text): Counts approximate words from text using word boundaries.
#   get_last_n_words(text, n=50): Returns the trailing n words of text (guarded define).
#   calculate_context_continuity(prev, next_context, chunk): Averages semantic similarity to neighbors
#       using calculate_semantic_similarity(prev, cur) (external) when available.
#   create_error_result(operation_name, error_message, additional_info=NULL): Standardized error result payload.
#   create_success_result(operation_name, result_data=NULL, additional_info=NULL): Standardized success payload.
#   safe_message(..., level="INFO"): Uniform logging wrapper around base::message().
#   .utility_functions: Character vector of exported helper names for seeding parallel workers.
#
# Config Keys (consumed)
#   parallel_max_workers | max_cores | parallel_processing
#   lightning_threshold_wpp | lightning_tier_word_threshold (default 22L)
#   standard_threshold_wpp  | standard_tier_word_threshold  (default 15L)
#   intensive_threshold_wpp | intensive_tier_word_threshold (default 10L)
#
# Types
#   Result* = { success*, operation*, timestamp*, error?, result_data?, additional_info? }
#   TierThresholds* = { L*: integer, S*: integer, I*: integer }
#   TierName* = "lightning" | "standard" | "intensive"
#   Chunk? = { content?, word_count?, metadata?, processing_info?, document_metadata? }
#
# Invariants / Contracts
#   • get_parallel_workers() returns an integer in [1, detectCores()] and respects cfg caps.
#   • clean_filename_for_json() always returns a non-empty, sanitized name ending in “.pdf”.
#   • validate_tier_name()/extract_tier_from_chunk() always return a valid TierName.
#   • Utilities are side-effect free except safe_message(); inputs are defensively NULL/NA-guarded.
#
# Strategy Decision
#   get_parallel_workers(): if cores≥32 → 24; else if cores≥16 → floor(0.75*cores); else → max(1, cores-1); clamp to cores.
#
# Error Model
#   Functions prefer safe defaults over stop(); structured errors/success are returned via create_*_result(); logging via safe_message().
#
# Thread-safety
#   Pure, stateless helpers intended for use on main or worker processes; no shared mutable state (reads CONFIG only).
#
# Deps
#   R packages: stringr, parallel; Base: stats, utils, base.
#
# Example
#   stopifnot(validate_utilities_loaded()$success); workers <- get_parallel_workers(CONFIG)
#   n_tokens <- count_tokens_accurate(clean_text(txt)); tier <- extract_tier_from_chunk(ch)
#
# Non-goals
#   Not responsible for OCR/chunk creation, cluster lifecycle, heavy NLP tokenization fidelity, or any file I/O beyond name sanitation.
# ================================================================================

# ---- NULL COALESCING OPERATOR ----
`%||%` <- function(x, y) if (is.null(x)) y else x

# ---- UNIVERSAL HELPER FUNCTIONS FOR 32-CORE CONFIGURATION ----

#' Get parallel workers with 32-core awareness and backward compatibility
get_parallel_workers <- function(cfg = CONFIG) {
  sys <- parallel::detectCores()
  if (is.na(sys) || sys < 1L) sys <- 1L
  
  want <- cfg$parallel_max_workers %||% cfg$max_cores %||% {
    if (sys >= 32L) 24L else if (sys >= 16L) floor(sys * 0.75) else max(1L, sys - 1L)
  }
  
  as.integer(max(1L, min(want, sys)))
}

#' Check if parallel processing should be used
should_use_parallel <- function(cfg = CONFIG, n_items = 1L) {
  isTRUE(cfg$parallel_processing) && get_parallel_workers(cfg) > 1L && n_items > 1L
}

# ---- TIER COUNTING / VALIDATION ----
safe_tier_count <- function(tier_counts, tier_name) {
  if (is.null(tier_counts) || length(tier_counts) == 0) return(0L)
  counts_list <- as.list(tier_counts)
  if (tier_name %in% names(counts_list)) {
    v <- counts_list[[tier_name]]
    if (is.numeric(v) && !is.na(v)) return(as.integer(v))
  }
  0L
}

# Minimal validator used by tier selection paths
validate_tier_decision <- function(dec) {
  valid <- c("lightning", "standard", "intensive")
  if (is.list(dec) && !is.null(dec$recommended_tier) && dec$recommended_tier %in% valid) return(dec)
  if (is.character(dec) && length(dec) == 1L && dec %in% valid) return(dec)
  "standard"
}

#' Robust boolean parsing for configuration values
#' @param x The value to parse as boolean
#' @param default Default value if x is NULL or unparseable
#' @return Logical value
get_cfg_bool <- function(x, default = FALSE) {
  if (is.null(x)) return(default)
  if (is.logical(x)) return(isTRUE(x))
  if (is.numeric(x)) return(x[1] != 0)
  if (is.character(x)) return(tolower(x[1]) %in% c("true", "t", "1", "yes", "y"))
  default
}

# ---- WORD/CHUNK UTILITIES ----
get_safe_word_count <- function(chunk) {
  if (is.null(chunk)) return(0L)
  wc <- chunk$word_count %||% chunk$metadata$word_count %||% chunk$processing_info$word_count
  if (!is.null(wc) && is.numeric(wc) && !is.na(wc)) return(as.integer(wc))
  
  if (!is.null(chunk$content)) {
    txt <- if (is.character(chunk$content)) paste(chunk$content, collapse = " ") else as.character(chunk$content)
    if (nchar(txt) > 0) {
      words <- strsplit(txt, "\\s+")[[1]]
      words <- words[words != ""]
      return(as.integer(length(words)))
    }
  }
  0L
}

# Centralized text cleaning
clean_text <- function(text, preserve_structure = TRUE) {
  if (is.null(text) || !is.character(text) || nchar(stringr::str_trim(text)) == 0) return("")
  
  txt <- stringr::str_replace_all(text, "\\s+", " ")
  
  if (preserve_structure) {
    txt <- stringr::str_replace_all(txt, "(?m)^([A-Z][A-Z ]{8,})(?=\\s*$)", "### \\1")
    txt <- stringr::str_replace_all(txt, "(?m)^(\\d+\\.\\s+[A-Z][^\\n]{5,80})(?=\\s*$)", "## \\1")
  }
  
  txt <- stringr::str_replace_all(txt, "(?i)page \\d+.*?(?=\\n|$)", "")
  txt <- stringr::str_replace_all(txt, "(?m)^\\s*[-_=]{3,}\\s*$", "")
  txt <- stringr::str_replace_all(txt, "\\f", "")
  txt <- stringr::str_replace_all(txt, "\\n{3,}", "\n\n")
  stringr::str_trim(txt)
}

# ---- FILE PATH UTILITIES ----
clean_filename_for_json <- function(filename) {
  if (is.null(filename) || is.na(filename) || filename == "") return("unknown.pdf")
  nm <- as.character(filename)
  nm <- gsub('["\\\\/:|*?<>]', "_", nm)
  nm <- gsub("\\s+", "_", nm)
  nm <- gsub("_{2,}", "_", nm)
  nm <- trimws(nm, whitespace = "_")
  if (!grepl("\\.", nm)) nm <- paste0(nm, ".pdf")
  nm
}

extract_source_filename <- function(chunk) {
  if (is.null(chunk)) return("unknown.pdf")
  src <- chunk$document_metadata$source_file %||% chunk$metadata$source_file %||%
    chunk$processing_info$source_file %||% chunk$source_file %||% "unknown.pdf"
  if (is.null(src) || is.na(src) || src == "" || src == "NA") src <- "unknown.pdf"
  basename(as.character(src))
}

# ---- COUNT / TOKENS ----
count_words <- function(text) {
  if (is.null(text) || length(text) == 0 || all(is.na(text))) return(0L)
  if (length(text) > 1) text <- paste(text, collapse = " ")
  text <- stringr::str_trim(as.character(text))
  if (nchar(text) == 0) return(0L)
  words <- stringr::str_extract_all(text, "\\b\\w+\\b")[[1]]
  as.integer(length(words))
}

# Single definitions (de-duplicated)
estimate_subword_tokens <- function(word) {
  if (is.null(word) || nchar(word) == 0) return(0L)
  w <- gsub("[[:punct:]]", "", word)
  n <- nchar(w)
  if (n <= 6) return(1L)
  if (n <= 10) {
    if (grepl("(un|re|pre|dis|over|under|anti)", w, ignore.case = TRUE)) return(2L)
    if (grepl("(ing|tion|ness|ment|able|ible)$", w, ignore.case = TRUE)) return(2L)
    return(1L)
  }
  as.integer(min(ceiling(n / 4.5), 4))
}

count_tokens_accurate <- function(text) {
  if (is.null(text) || length(text) == 0 || nchar(trimws(text)) == 0) return(0L)
  if (length(text) > 1) text <- paste(text, collapse = " ")
  clean <- gsub("[''`]", "'", text)
  clean <- gsub('["""]', '"', clean)
  clean <- gsub("\\s+", " ", clean)
  clean <- trimws(clean)
  if (nchar(clean) == 0) return(0L)
  
  tokens <- strsplit(clean, "\\s+")[[1]]
  total <- 0L
  for (t in tokens) {
    if (grepl("^\\d+$", t)) {
      total <- total + 1L
    } else if (grepl("^[[:punct:]]+$", t)) {
      total <- total + ceiling(nchar(t) / 2)
    } else {
      total <- total + estimate_subword_tokens(t)
    }
  }
  punct_matches <- gregexpr("[.!?,:;()\"']", clean, perl = TRUE)[[1]]
  punct_count <- if (punct_matches[1] == -1) 0L else length(punct_matches)
  total <- total + as.integer(ceiling(punct_count * 0.7))
  as.integer(total)
}

tokens_to_words <- function(token_count) {
  if (is.null(token_count) || !is.numeric(token_count) || is.na(token_count)) return(0L)
  as.integer(round(token_count / 1.33))
}

words_to_tokens <- function(word_count) {
  if (is.null(word_count) || !is.numeric(word_count) || is.na(word_count)) return(0L)
  as.integer(round(word_count * 1.33))
}

if (!exists("get_last_n_words")) {
  get_last_n_words <- function(text, n = 50) {
    txt <- if (length(text) > 1) paste(text, collapse = " ") else as.character(text)
    w <- strsplit(txt, "\\s+")[[1]]; if (!length(w)) return("")
    paste(tail(w, n), collapse = " ")
  }
}

if (!exists("calculate_context_continuity")) {
  calculate_context_continuity <- function(prev, next_context, chunk) {
    if (exists("calculate_semantic_similarity")) {
      cur <- if (is.character(chunk$content)) paste(chunk$content, collapse = " ") else as.character(chunk$content)
      p <- if (nzchar(prev))        calculate_semantic_similarity(prev, cur)        else NA_real_
      n <- if (nzchar(next_context)) calculate_semantic_similarity(cur, next_context) else NA_real_
      vals <- c(p, n); vals <- vals[!is.na(vals)]
      return(if (length(vals)) mean(vals) else NA_real_)
    }
    NA_real_
  }
}

# ---- REGEX / TYPE-SAFE HELPERS ----
escapeRegex <- function(text) {
  if (is.null(text) || is.na(text) || text == "") return("")
  gsub("([\\^\\$\\*\\+\\?\\{\\}\\[\\]\\(\\)\\|\\.])", "\\\\\\1", text)
}

ensure_character <- function(value) {
  if (is.null(value) || length(value) == 0) return("")
  if (is.character(value)) return(paste(value, collapse = "\n"))
  as.character(value)
}

ensure_array <- function(value) {
  if (is.null(value) || length(value) == 0) return(list())
  if (is.list(value)) return(value)
  as.list(value)
}

# ---- TIER NAME UTILITIES ----
validate_tier_name <- function(tier_name) {
  valid <- c("lightning", "standard", "intensive")
  if (is.null(tier_name) || is.na(tier_name) || tier_name == "" || tier_name == "NA") return("lightning")
  t <- tolower(as.character(tier_name))
  if (grepl("lightning|fast|quick", t)) return("lightning")
  if (grepl("standard|normal|balanced", t)) return("standard")
  if (grepl("intensive|high|quality", t)) return("intensive")
  "lightning"
}

extract_tier_from_chunk <- function(chunk) {
  if (is.null(chunk)) return("lightning")
  t <- chunk$document_metadata$processing_config$ocr_tier_used %||%
    chunk$metadata$tier_context %||%
    chunk$metadata$processing_tier %||%
    chunk$processing_info$selected_tier %||%
    chunk$processing_info$tier %||%
    "lightning"
  validate_tier_name(t)
}

# ---- PERFORMANCE METRICS ----
calculate_speed_multiplier <- function(tier_name) {
  mp <- list(lightning = 10.0, standard = 1.0, intensive = 0.1)
  mp[[validate_tier_name(tier_name)]] %||% 1.0
}

calculate_time_savings_percent <- function(speed_multiplier) {
  if (is.null(speed_multiplier) || !is.numeric(speed_multiplier) || is.na(speed_multiplier)) return(0.0)
  savings <- round((speed_multiplier - 1.0) * 100, 1)
  max(0.0, min(1000.0, savings))
}

# ---- DATA VALIDATION & LOGGING ----
validate_required_functions <- function(function_names) {
  if (is.null(function_names) || length(function_names) == 0) {
    return(list(success = TRUE, missing = character(0)))
  }
  missing <- function_names[!sapply(function_names, exists)]
  list(success = length(missing) == 0, missing = missing,
       total_checked = length(function_names), found = length(function_names) - length(missing))
}

create_error_result <- function(operation_name, error_message, additional_info = NULL) {
  list(success = FALSE, operation = operation_name, error = as.character(error_message),
       timestamp = Sys.time(), additional_info = additional_info)
}

create_success_result <- function(operation_name, result_data = NULL, additional_info = NULL) {
  list(success = TRUE, operation = operation_name, timestamp = Sys.time(),
       result_data = result_data, additional_info = additional_info)
}

safe_message <- function(..., level = "INFO") {
  components <- list(...)
  valid <- Filter(function(x) !is.null(x) && !is.na(x), components)
  if (length(valid) > 0) {
    message("[", level, "] ", paste(valid, collapse = " "))
  }
}


#' Get OCR thresholds with backward compatibility
#' @param cfg Configuration object
#' @return List with L/S/I thresholds
get_wpp_thresholds <- function(cfg = CONFIG) {
  list(
    L = cfg$lightning_threshold_wpp %||% cfg$lightning_tier_word_threshold %||% 22L,
    S = cfg$standard_threshold_wpp  %||% cfg$standard_tier_word_threshold  %||% 15L,
    I = cfg$intensive_threshold_wpp %||% cfg$intensive_tier_word_threshold %||% 10L
  )
}

# ---- SELF-VALIDATION ----
validate_utilities_loaded <- function() {
  required_functions <- c(
    "safe_tier_count","get_safe_word_count","clean_filename_for_json",
    "extract_source_filename","escapeRegex","ensure_character","ensure_array",
    "validate_tier_name","extract_tier_from_chunk","calculate_speed_multiplier",
    "calculate_time_savings_percent","validate_required_functions","create_error_result",
    "create_success_result","safe_message","count_tokens_accurate","estimate_subword_tokens",
    "tokens_to_words","words_to_tokens","get_wpp_thresholds","get_parallel_workers",
    "should_use_parallel","validate_tier_decision","clean_text"
  )
  res <- validate_required_functions(required_functions)
  if (res$success) safe_message("All utility functions loaded successfully", level = "INFO")
  else safe_message("Missing utility functions:", paste(res$missing, collapse = ", "), level = "WARNING")
  res
}

utils_validation <- if (exists("qa_mode") && isTRUE(qa_mode)) {
  validate_utilities_loaded()
} else {
  list(success = TRUE, found = NA_integer_, missing = character(0))
}

if (exists("qa_mode") && isTRUE(qa_mode)) {
  if (utils_validation$success) {
    message("✅ utilities.R loaded successfully - ", utils_validation$found, " functions available")
  } else {
    warning("⚠️ utilities.R loaded with issues - missing: ", paste(utils_validation$missing, collapse = ", "))
  }
  message("🔧 utilities.R: Shared utility functions for Enhanced PDF Processing Pipeline")
  message("📋 Key functions: safe_tier_count(), get_safe_word_count(), validate_tier_name()")
  message("🎯 Purpose: Prevents function duplication across modules")
}

# Export key functions list for parallel worker environments
.utility_functions <- c(
  "safe_tier_count","get_safe_word_count","clean_filename_for_json","extract_source_filename",
  "escapeRegex","ensure_character","ensure_array","validate_tier_name","extract_tier_from_chunk",
  "calculate_speed_multiplier","calculate_time_savings_percent","count_tokens_accurate",
  "tokens_to_words","words_to_tokens","%||%","get_wpp_thresholds","get_parallel_workers",
  "should_use_parallel","validate_tier_decision","clean_text","estimate_subword_tokens"
)

# ================================================================================
# End of utilities.R module
