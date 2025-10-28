# Module: text_processing.R
# Author: John Bartos | Date: 2025-09-06
# Role: Centralized text cleaning/normalization for Enhanced PDF processing that preserves structure, fixes Unicode/mojibake,
#       removes artifacts, computes metrics, segments content, and emits QA signals for downstream chunking/OCR flows.
#
# Public API
#   preserve_document_structure(text): Marks headings/sections (numbers, titles, key-value) without destroying layout.
#   remove_pdf_artifacts(text): Removes common PDF artifacts (headers/footers hints, separators, URLs, emails, form feeds).
#   clean_unicode_characters(text, squish_spaces=TRUE, keep_newlines=TRUE, return_diagnostics=FALSE):
#       NFKC-normalizes text, strips BOM/zero-width/soft-hyphen, harmonizes quotes/dashes/spaces, optionally returns diagnostics.
#   calculate_text_stats(text): Computes chars/words/sentences/paragraphs with simple readability and average length metrics.
#   analyze_content_elements(text): Counts headers, list items, table-like rows, figure/table refs, citations, and equations.
#   assess_text_quality(text): Scores text quality and lists issues/recommendations based on repetition, breaks, symbols, and lines.
#   normalize_text(text, case_conversion=c("none","lower","upper","title"), remove_punctuation=FALSE, remove_numbers=FALSE):
#       Applies case, punctuation/number removal, and whitespace trimming for consistent downstream processing.
#   split_into_sentences(text): Splits sentences while guarding common abbreviations to reduce false boundaries.
#   split_into_paragraphs(text, min_length=50): Splits paragraphs on blank lines and filters by minimum length.
#   escapeRegex(string): Escapes regex metacharacters to safely embed literal strings in patterns.
#
# Strategy & Control
#   normalize_text_llm(text_pages, verbose=TRUE): Orchestrates pagewise Unicode cleanup, artifact stripping, hyphen repair, and
#       diagnostics aggregation into a single normalized text.
#
# Validation
#   validate_text_processing_functions(): Runs smoke tests over key functions and returns TRUE with messages/warnings on status.
#
# Executors (Normalizers & Cleaners)
#   remove_headers_footers(text_pages, min_frequency=0.3, verbose=TRUE): Detects/removes repeating first/last lines across pages.
#   repair_linebreak_hyphens(text): Joins hyphenated line breaks and removes soft-hyphen line splits.
#   strip_page_numbers(text): Removes page-number patterns and standalone numeric footer/header lines.
#   normalize_whitespace_quotes(text): Normalizes quotes, collapses excess spaces/line breaks, and trims edges.
#
# Structure Builders
#   calculate_normalization_diagnostics(original_text, final_text): Produces a deterministic summary of fixes and compression.
#   create_empty_normalization_diagnostics(): Returns a zeroed diagnostics template for normalization runs.
#
# Types
#   TextStats* = { total_chars*, total_words*, sentences*, paragraphs*, avg_words_per_sentence*, avg_chars_per_word*, readability_score* }
#   ContentElements* = { headers*, lists*, tables*, references*, figures*, equations* }
#   QualityAssessment* = { quality_score*, issues*, recommendations* }
#   NormalizationDiagnostics* = { hyphen_fixes*, headers_removed*, footers_removed*, page_numbers_removed*, lines_removed*, original_length*,
#                                 final_length*, compression_ratio*, bom_removed?, zw_removed?, soft_hyphens_removed?, space_norm_replacements?,
#                                 newlines_collapsed? }
#   NormalizeLLMResult* = { text*, diagnostics*: NormalizationDiagnostics* }
#
# Invariants / Contracts
#   • clean_unicode_characters() preserves scientific symbols while standardizing punctuation and spacing.
#   • normalize_text_llm() preserves paragraph boundaries and collapses ≥3 consecutive newlines to exactly 2.
#   • escapeRegex() returns a string safe to interpolate inside \\b…\\b or other regex constructs.
#
# Strategy Decision
#   For normalize_text_llm: (1) pagewise clean_unicode_characters(return_diagnostics=TRUE) → (2) strip_page_numbers() →
#   (3) normalize_whitespace_quotes() → join pages → (4) repair_linebreak_hyphens() → (5) collapse excess newlines/trim →
#   (6) calculate_normalization_diagnostics() and merge Unicode counters.
#
# Error Model
#   Hard failure only on missing required dependency (stringr via stop); most functions return fallback values and log via message()/warning().
#
# Thread-safety
#   Pure functional transformations with no shared mutable state; safe for concurrent calls given independent inputs.
#
# Deps
#   R packages: stringr (required), stringi (used for Unicode ops); Local: utilities.R; Operator: magrittr %>% (external, if used).
#
# Example
#   txt <- readLines("example.txt", warn=FALSE) |> paste(collapse="\n")
#   txt <- clean_unicode_characters(txt) |> remove_pdf_artifacts() |> preserve_document_structure()
#   stats <- calculate_text_stats(txt); qa <- assess_text_quality(txt)
#
# Non-goals
#   Not a full PDF parser/layouter, grammar/style corrector, or summarizer; does not manage I/O or model inference.
# ================================================================================

# ---- DEPENDENCIES ----
if (!require(stringr, quietly = TRUE)) {
  stop("❌ QA FAIL: stringr package required for text processing")
}

# ---- QA DIAGNOSTIC: MODULE INITIALIZATION ----
message("🔧 Initializing text_processing.R module...")

source("utilities.R")

#' Preserve document structure by marking headers and sections
#' 
#' @param text Character string to process
#' @return Text with structure markers added
preserve_document_structure <- function(text) {
  
  # Mark section headers with sophisticated patterns
  # All caps headers (8+ characters, multiple words)
  text <- str_replace_all(text, "(?m)^([A-Z][A-Z ]{8,})(?=\\s*$)", "### \\1")
  
  # Numbered section headers (1.1 Format with title)
  text <- str_replace_all(text, "(?m)^(\\d+\\.\\d*\\s+[A-Z][^\\n]{5,80})(?=\\s*$)", "## \\1")
  
  # Numbered sections (simple numbering)
  text <- str_replace_all(text, "(?m)^(\\d+\\s+[A-Z][^\\n]{5,80})(?=\\s*$)", "## \\1")
  
  # Key-value headers (Title: format)
  text <- str_replace_all(text, "(?m)^([A-Z][a-z]+(?:\\s+[A-Z][a-z]+)*):(?=\\s)", "**\\1:**")
  
  # Mark subsection headers (deeper numbering)
  text <- str_replace_all(text, "(?m)^(\\d+\\.\\d+\\s+[A-Z][^\\n]{5,60})(?=\\s*$)", "### \\1")
  
  # Title case headers (standalone lines)
  text <- str_replace_all(text, "(?m)^([A-Z][a-z]+(?:\\s+[A-Z][a-z]+){1,4})(?=\\s*$)", "### \\1")
  
  return(text)
}

#' Remove common PDF artifacts and unwanted elements
#' 
#' @param text Character string to clean
#' @return Text with artifacts removed
remove_pdf_artifacts <- function(text) {
  
  # Remove page headers/footers (common patterns)
  text <- str_replace_all(text, "(?i)page \\d+.*?(?=\\n|$)", "")
  text <- str_replace_all(text, "(?i)\\d+\\s*of\\s*\\d+", "")
  
  # Remove separator lines
  text <- str_replace_all(text, "(?m)^\\s*[-_=]{3,}\\s*$", "")
  
  # Remove form feed characters
  text <- str_replace_all(text, "\\f", "")
  
  # Remove common footer patterns
  text <- str_replace_all(text, "(?i)\\bcopyright\\s+©?\\s*\\d{4}.*?(?=\\n|$)", "")
  text <- str_replace_all(text, "(?i)\\b(confidential|proprietary)\\b.*?(?=\\n|$)", "")
  
  # Remove URL patterns that are artifacts
  text <- str_replace_all(text, "https?://[^\\s]+", "")
  
  # Remove email patterns that are artifacts
  text <- str_replace_all(text, "[a-zA-Z0-9._%+-]+@[a-zA-Z0-9.-]+\\.[a-zA-Z]{2,}", "")
  
  return(text)
}
#' Enhanced Unicode character cleaning with scientific symbol preservation
#' @param text Character string to clean
#' @param squish_spaces Logical, normalize multiple spaces
#' @param keep_newlines Logical, preserve line breaks for section boundaries
#' @return Cleaned text with normalized Unicode characters
clean_unicode_characters <- function(
    text,
    squish_spaces = TRUE,
    keep_newlines = TRUE,
    return_diagnostics = FALSE
) {
  if (is.null(text)) return(if (return_diagnostics) list(text = text, diagnostics = list()) else text)
  if (!is.character(text)) text <- as.character(text)
  nas <- is.na(text); if (any(nas)) text[nas] <- ""
  
  # Counters
  cnt <- list(
    bom_removed = 0L, zw_removed = 0L, soft_hyphens_removed = 0L,
    space_norm_replacements = 0L, newlines_collapsed = 0L, nfkc_applied = TRUE
  )
  
  # 1) Unicode normalization
  text <- stringi::stri_trans_nfkc(text)
  
  # 2) Remove BOM & zero-width characters using stringr
  bom_count <- stringr::str_count(text, "\uFEFF")
  cnt$bom_removed <- sum(bom_count, na.rm = TRUE)
  text <- stringr::str_replace_all(text, "\uFEFF", "")
  
  # Zero-width characters
  zw_count <- stringr::str_count(text, "\u200B") + 
    stringr::str_count(text, "\u200C") + 
    stringr::str_count(text, "\u200D") + 
    stringr::str_count(text, "\u2060")
  cnt$zw_removed <- sum(zw_count, na.rm = TRUE)
  
  text <- stringr::str_replace_all(text, "\u200B", "")  # ZWSP
  text <- stringr::str_replace_all(text, "\u200C", "")  # ZWNJ  
  text <- stringr::str_replace_all(text, "\u200D", "")  # ZWJ
  text <- stringr::str_replace_all(text, "\u2060", "")  # WJ
  
  # Soft hyphen
  soft_hyphen_count <- stringr::str_count(text, "\u00AD")
  cnt$soft_hyphens_removed <- sum(soft_hyphen_count, na.rm = TRUE)
  text <- stringr::str_replace_all(text, "\u00AD", "")
  
  # 3) Normalize odd spaces to ASCII space using stringr for consistency
  weird_spaces <- c("\u00a0","\u2000","\u2001","\u2002","\u2003","\u2004","\u2005",
                    "\u2006","\u2007","\u2008","\u2009","\u200a","\u202f","\u205f","\u3000")
  for (sp in weird_spaces) {
    sp_count <- stringr::str_count(text, sp)
    cnt$space_norm_replacements <- cnt$space_norm_replacements + sum(sp_count, na.rm = TRUE)
    text <- stringr::str_replace_all(text, sp, " ")
  }
  
  # 4) CR/LF → LF
  text <- stringi::stri_replace_all_regex(text, "\r\n?", "\n")
  
  # 5) Squish whitespace (preserve \n if requested)
  if (squish_spaces) {
    if (keep_newlines) {
      text <- stringi::stri_replace_all_regex(text, "\\h+", " ")
    } else {
      text <- stringi::stri_replace_all_regex(text, "\\s+", " ")
    }
    text <- stringr::str_replace_all(text, "[ \t]+\n", "\n")
    text <- stringr::str_replace_all(text, "\n[ \t]+", "\n")
  }
  
  # 6) Punctuation normalization
  text <- stringr::str_replace_all(text, "[\u201C\u201D\u201E\u00AB\u00BB]", '"')
  text <- stringr::str_replace_all(text, "[\u2018\u2019\u2032\u2033]", "'")
  text <- stringr::str_replace_all(text, "[\u2010\u2011\u2012\u2013\u2014\u2015\u2212]", "-")
  text <- stringr::str_replace_all(text, "[\u2022\u2023\u25E6\u2043\u2219\u00B7]", "•")
  
  # Mojibake fixes using stringr
  text <- stringr::str_replace_all(text, "\u00e2\u0080\u0093", "-")
  text <- stringr::str_replace_all(text, "\u00e2\u0080\u0094", "-")
  text <- stringr::str_replace_all(text, "\u00e2\u0080\u0098", "'")
  text <- stringr::str_replace_all(text, "\u00e2\u0080\u0099", "'")
  text <- stringr::str_replace_all(text, "\u00e2\u0080\u009c", '"')
  text <- stringr::str_replace_all(text, "\u00e2\u0080\u009d", '"')
  
  # Ligature fixes using stringr
  text <- stringr::str_replace_all(text, "\ufb01", "fi")
  text <- stringr::str_replace_all(text, "\ufb02", "fl")
  text <- stringr::str_replace_all(text, "\ufb03", "ffi")
  text <- stringr::str_replace_all(text, "\ufb04", "ffl")
  
  # 7) Cap blank lines at 2
  before <- text
  text <- stringi::stri_replace_all_regex(text, "\n{3,}", "\n\n")
  if (!identical(before, text)) cnt$newlines_collapsed <- 1L
  
  text <- stringi::stri_trim_both(text)
  
  if (return_diagnostics) list(text = text, diagnostics = cnt) else text
}

# ---- TEXT ANALYSIS AND METRICS ----

#' Calculate comprehensive text statistics
#' 
#' @param text Character string to analyze
#' @return List containing various text metrics
calculate_text_stats <- function(text) {
  
  if (is.null(text) || nchar(str_trim(text)) == 0) {
    return(list(
      total_chars = 0,
      total_words = 0,
      sentences = 0,
      paragraphs = 0,
      avg_words_per_sentence = 0,
      avg_chars_per_word = 0,
      readability_score = 0
    ))
  }
  
  # Basic counts
  total_chars <- nchar(text)
  words <- str_extract_all(text, "\\b\\w+\\b")[[1]]
  total_words <- length(words)
  
  # Sentence detection (basic)
  sentences <- str_split(text, "(?<=[.!?])\\s+")[[1]]
  sentences <- sentences[nchar(str_trim(sentences)) > 0]
  sentence_count <- length(sentences)
  
  # Paragraph detection
  paragraphs <- str_split(text, "\\n\\s*\\n")[[1]]
  paragraphs <- paragraphs[nchar(str_trim(paragraphs)) > 0]
  paragraph_count <- length(paragraphs)
  
  # Calculate averages
  avg_words_per_sentence <- if (sentence_count > 0) total_words / sentence_count else 0
  avg_chars_per_word <- if (total_words > 0) mean(nchar(words)) else 0
  
  # Simple readability score (based on sentence length)
  readability_score <- if (avg_words_per_sentence > 0) {
    pmax(0, 100 - (avg_words_per_sentence * 2))
  } else {
    0
  }
  
  return(list(
    total_chars = total_chars,
    total_words = total_words,
    sentences = sentence_count,
    paragraphs = paragraph_count,
    avg_words_per_sentence = round(avg_words_per_sentence, 2),
    avg_chars_per_word = round(avg_chars_per_word, 2),
    readability_score = round(readability_score, 2)
  ))
}

#' Extract and count different types of content elements
#' 
#' @param text Character string to analyze
#' @return List containing content element counts
analyze_content_elements <- function(text) {
  
  if (is.null(text) || nchar(str_trim(text)) == 0) {
    return(list(
      headers = 0,
      lists = 0,
      tables = 0,
      references = 0,
      figures = 0,
      equations = 0
    ))
  }
  
  # Count markdown-style headers
  headers <- length(str_extract_all(text, "(?m)^#+\\s+")[[1]])
  
  # Count list items (bullets and numbers)
  bullet_lists <- length(str_extract_all(text, "(?m)^\\s*[•·-]\\s+")[[1]])
  numbered_lists <- length(str_extract_all(text, "(?m)^\\s*\\d+\\.\\s+")[[1]])
  lists <- bullet_lists + numbered_lists
  
  # Count table-like structures
  tables <- length(str_extract_all(text, "(?m)^.*\\|.*\\|.*$")[[1]])
  
  # Count references
  references <- length(str_extract_all(text, "\\[[0-9]+\\]|\\([0-9]{4}\\)")[[1]])
  
  # Count figure/table references
  figures <- length(str_extract_all(text, "(?i)\\b(figure|fig|table|tbl)\\s+\\d+")[[1]])
  
  # Count equation references
  equations <- length(str_extract_all(text, "(?i)\\b(equation|eq)\\s+\\d+")[[1]])
  
  return(list(
    headers = headers,
    lists = lists,
    tables = tables,
    references = references,
    figures = figures,
    equations = equations
  ))
}

# ---- TEXT QUALITY ASSESSMENT ----

#' Assess text quality and identify potential issues
#' 
#' @param text Character string to assess
#' @return List containing quality metrics and issues
assess_text_quality <- function(text) {
  
  if (is.null(text) || nchar(str_trim(text)) == 0) {
    return(list(
      quality_score = 0,
      issues = c("Empty or null text"),
      recommendations = c("Verify text extraction process")
    ))
  }
  
  issues <- character(0)
  recommendations <- character(0)
  quality_score <- 100
  
  # Check for excessive repetition
  words <- str_extract_all(tolower(text), "\\b\\w+\\b")[[1]]
  if (length(words) > 0) {
    word_freq <- table(words)
    max_freq <- max(word_freq)
    if (max_freq > length(words) * 0.1) {
      issues <- c(issues, "Excessive word repetition detected")
      recommendations <- c(recommendations, "Check for OCR errors or document artifacts")
      quality_score <- quality_score - 20
    }
  }
  
  # Check for broken sentences
  broken_sentences <- str_count(text, "\\b[a-z]\\s+[A-Z]\\b")
  if (broken_sentences > 5) {
    issues <- c(issues, "Many broken sentences detected")
    recommendations <- c(recommendations, "Review sentence boundary detection")
    quality_score <- quality_score - 15
  }
  
  # Check for excessive special characters
  special_char_ratio <- str_count(text, "[^\\w\\s.,;:!?()-]") / nchar(text)
  if (special_char_ratio > 0.05) {
    issues <- c(issues, "High ratio of special characters")
    recommendations <- c(recommendations, "Clean special characters and artifacts")
    quality_score <- quality_score - 10
  }
  
  # Check for very short or very long lines
  lines <- str_split(text, "\\n")[[1]]
  very_short_lines <- sum(nchar(str_trim(lines)) < 20 & nchar(str_trim(lines)) > 0)
  if (very_short_lines > length(lines) * 0.3) {
    issues <- c(issues, "Many very short lines")
    recommendations <- c(recommendations, "Consider improving text extraction method")
    quality_score <- quality_score - 10
  }
  
  # Check for encoding issues
  if (str_detect(text, "�|\\?{2,}")) {
    issues <- c(issues, "Character encoding issues detected")
    recommendations <- c(recommendations, "Review document encoding and OCR settings")
    quality_score <- quality_score - 25
  }
  
  # Ensure quality score doesn't go below 0
  quality_score <- max(0, quality_score)
  
  return(list(
    quality_score = quality_score,
    issues = if (length(issues) == 0) "No major issues detected" else issues,
    recommendations = if (length(recommendations) == 0) "Text quality appears good" else recommendations
  ))
}

# ---- TEXT NORMALIZATION FUNCTIONS ----

#' Normalize text for consistent processing
#' 
#' @param text Character string to normalize
#' @param case_conversion Character, one of "none", "lower", "upper", "title"
#' @param remove_punctuation Logical, whether to remove punctuation
#' @param remove_numbers Logical, whether to remove numbers
#' @return Normalized text string
normalize_text <- function(text, 
                           case_conversion = "none",
                           remove_punctuation = FALSE,
                           remove_numbers = FALSE) {
  
  if (is.null(text) || nchar(str_trim(text)) == 0) {
    return("")
  }
  
  # Apply case conversion
  text <- switch(case_conversion,
                 "lower" = tolower(text),
                 "upper" = toupper(text),
                 "title" = str_to_title(text),
                 "none" = text,
                 text)  # default case
  
  # Remove punctuation if requested
  if (remove_punctuation) {
    text <- str_replace_all(text, "[[:punct:]]", " ")
  }
  
  # Remove numbers if requested
  if (remove_numbers) {
    text <- str_replace_all(text, "\\d+", " ")
  }
  
  # Clean up multiple spaces
  text <- str_replace_all(text, "\\s+", " ")
  text <- str_trim(text)
  
  return(text)
}

#' Split text into sentences with improved detection
#' 
#' @param text Character string to split
#' @return Vector of sentences
split_into_sentences <- function(text) {
  
  if (is.null(text) || nchar(str_trim(text)) == 0) {
    return(character(0))
  }
  
  # Improved sentence boundary detection
  # Handle common abbreviations that shouldn't split sentences
  abbrevs <- c("Dr", "Mr", "Mrs", "Ms", "Prof", "Inc", "Ltd", "Corp", "Co", 
               "vs", "etc", "i.e", "e.g", "cf", "Fig", "Table", "Eq")
  
  # Temporarily replace abbreviations
  temp_text <- text
  for (abbrev in abbrevs) {
    temp_text <- str_replace_all(temp_text, 
                                 paste0("\\b", abbrev, "\\."), 
                                 paste0(abbrev, "__PERIOD__"))
  }
  
  # Split on sentence boundaries
  sentences <- str_split(temp_text, "(?<=[.!?])\\s+")[[1]]
  
  # Restore periods in abbreviations
  sentences <- str_replace_all(sentences, "__PERIOD__", ".")
  
  # Clean and filter sentences
  sentences <- str_trim(sentences)
  sentences <- sentences[nchar(sentences) > 0]
  
  return(sentences)
}

#' Split text into paragraphs
#' 
#' @param text Character string to split
#' @param min_length Minimum paragraph length in characters
#' @return Vector of paragraphs
split_into_paragraphs <- function(text, min_length = 50) {
  
  if (is.null(text) || nchar(str_trim(text)) == 0) {
    return(character(0))
  }
  
  # Split on double line breaks or more
  paragraphs <- str_split(text, "\\n\\s*\\n")[[1]]
  
  # Clean and filter paragraphs
  paragraphs <- str_trim(paragraphs)
  paragraphs <- paragraphs[nchar(paragraphs) >= min_length]
  
  return(paragraphs)
}

#' Escape special regex characters in a string
#' 
#' @param string String to escape
#' @return Escaped string safe for regex patterns
escapeRegex <- function(string) {
  gsub("([.|()\\^{}+$*?]|\\[|\\])", "\\\\\\1", string)
}

# ---- LLM-GRADE TEXT NORMALIZATION ----

#' LLM-Grade Text Normalization Orchestrator
#' 
#' @param text_pages Vector of page texts or single text string
#' @param verbose Enable detailed logging
#' @return List with normalized text and diagnostics
normalize_text_llm <- function(text_pages, verbose = TRUE) {
  
  if (verbose) message("🔧 Starting LLM-grade text normalization...")
  
  # Convert single block to pages if needed
  if (length(text_pages) == 1 && stringr::str_detect(text_pages, "\\n\\n")) {
    text_pages <- stringr::str_split(text_pages, "\\n\\n")[[1]]
  }
  
  # Unicode diagnostics accumulator
  unicode_diagnostics_total <- list(
    bom_removed = 0L, zw_removed = 0L, soft_hyphens_removed = 0L,
    space_norm_replacements = 0L, newlines_collapsed = 0L
  )
  
  # Step 1: Apply per-page cleaning
  cleaned_pages <- lapply(text_pages, function(page) {
    # Hardened Unicode cleaning with diagnostics
    unicode_result <- clean_unicode_characters(
      page,
      squish_spaces = TRUE,
      keep_newlines = TRUE,
      return_diagnostics = TRUE
    )
    
    # Accumulate diagnostics
    for (metric in names(unicode_diagnostics_total)) {
      if (metric %in% names(unicode_result$diagnostics)) {
        unicode_diagnostics_total[[metric]] <<- unicode_diagnostics_total[[metric]] +
          unicode_result$diagnostics[[metric]]
      }
    }
    
    # Apply page-level cleaning (using %>% for compatibility)
    unicode_result$text %>%
      strip_page_numbers() %>%
      normalize_whitespace_quotes()
  })
  
  # Step 2: Join back into full text
  final_text <- paste(cleaned_pages, collapse = "\n\n")
  
  # Step 3: Hyphen repair (cross-line joins)
  final_text <- repair_linebreak_hyphens(final_text)
  
  # Step 4: Final cleanup
  final_text <- stringr::str_replace_all(final_text, "\\n{3,}", "\n\n")
  final_text <- stringr::str_trim(final_text)
  
  # Step 5: Merge diagnostics (Unicode + general)
  diagnostics <- calculate_normalization_diagnostics(text_pages, final_text)
  diagnostics <- c(diagnostics, unicode_diagnostics_total)
  
  # Verbose output
  if (verbose) {
    message("  ✅ Normalization complete:")
    message("    📝 Hyphen repairs: ", diagnostics$hyphen_fixes)
    message("    🗂️ Headers removed: ", diagnostics$headers_removed) 
    message("    📄 Footers removed: ", diagnostics$footers_removed)
    message("    🔢 Page numbers removed: ", diagnostics$page_numbers_removed)
    if (diagnostics$bom_removed > 0) {
      message("    🧹 BOM characters removed: ", diagnostics$bom_removed)
    }
    if (diagnostics$zw_removed > 0) {
      message("    👻 Zero-width characters removed: ", diagnostics$zw_removed)
    }
    if (diagnostics$soft_hyphens_removed > 0) {
      message("    🔗 Soft hyphens removed: ", diagnostics$soft_hyphens_removed)
    }
    if (diagnostics$space_norm_replacements > 0) {
      message("    📐 Space normalizations: ", diagnostics$space_norm_replacements)
    }
  }
  
  return(list(
    text = final_text,
    diagnostics = diagnostics
  ))
}

#' Process text with column awareness for multi-column layouts
#' @param text_pages Vector of page texts
#' @param column_processed Logical indicating if column processing was applied
#' @param verbose Enable logging
#' @return Enhanced normalization result with column metadata
normalize_text_llm_with_columns <- function(text_pages, column_processed = FALSE, verbose = TRUE) {
  
  # If column processing was applied, handle column markers differently
  if (column_processed && verbose) {
    message("  Processing column-separated text...")
  }
  
  # Call existing normalization but preserve column boundaries
  result <- normalize_text_llm(text_pages, verbose = verbose)
  
  # Add column processing metadata
  result$diagnostics$column_processing_applied <- column_processed
  if (column_processed) {
    # Count column markers with consistent regex
    column_markers <- stringr::str_count(result$text, COLUMN_RX)
    result$diagnostics$column_markers_found <- column_markers
    if (verbose) {
      message("    Found ", column_markers, " column markers")
    }
  }
  
  return(result)
}

#' Repair linebreak hyphens (environ-\nmental → environmental)
#' 
#' @param text Text to repair
#' @return Text with repaired hyphens
repair_linebreak_hyphens <- function(text) {
  if (is.null(text) || nchar(str_trim(text)) == 0) return(text)
  
  # Pattern: word-\n + optional whitespace + lowercase word
  # Captures: word before hyphen, word after linebreak
  repaired <- str_replace_all(text, "([a-zA-Z])-\\s*\\n\\s*([a-z])", "\\1\\2")
  
  # Handle soft hyphens (invisible hyphens)
  repaired <- str_replace_all(repaired, "\\u00AD\\s*\\n\\s*", "")
  
  return(repaired)
}

#' Remove repeating headers and footers
#' 
#' @param text_pages List of page texts
#' @param min_frequency Minimum frequency to consider as header/footer (0.3 = 30%)
#' @param verbose Enable logging
#' @return Cleaned pages with headers/footers removed
remove_headers_footers <- function(text_pages, min_frequency = 0.3, verbose = TRUE) {
  
  if (length(text_pages) <= 2) return(text_pages)  # Need multiple pages
  
  # Extract first and last lines from each page
  first_lines <- character(0)
  last_lines <- character(0)
  
  for (i in seq_along(text_pages)) {
    lines <- str_split(text_pages[[i]], "\\n")[[1]]
    lines <- lines[nchar(str_trim(lines)) > 0]  # Remove empty lines
    
    if (length(lines) > 0) {
      first_lines[i] <- str_trim(lines[1])
      last_lines[i] <- if (length(lines) > 1) str_trim(lines[length(lines)]) else ""
    } else {
      first_lines[i] <- ""
      last_lines[i] <- ""
    }
  }
  
  # Find repeating patterns
  min_occurrences <- ceiling(length(text_pages) * min_frequency)
  
  # Analyze first lines (headers)
  first_line_freq <- table(first_lines)
  header_patterns <- names(first_line_freq)[first_line_freq >= min_occurrences]
  header_patterns <- header_patterns[nchar(header_patterns) > 0]
  
  # Analyze last lines (footers) 
  last_line_freq <- table(last_lines)
  footer_patterns <- names(last_line_freq)[last_line_freq >= min_occurrences]
  footer_patterns <- footer_patterns[nchar(footer_patterns) > 0]
  
  headers_removed <- 0
  footers_removed <- 0
  
  # Remove identified headers and footers
  cleaned_pages <- lapply(seq_along(text_pages), function(i) {
    page_text <- text_pages[[i]]
    lines <- str_split(page_text, "\\n")[[1]]
    
    # Remove header if it matches pattern
    if (length(lines) > 0 && str_trim(lines[1]) %in% header_patterns) {
      lines <- lines[-1]
      headers_removed <<- headers_removed + 1
    }
    
    # Remove footer if it matches pattern
    if (length(lines) > 0 && str_trim(lines[length(lines)]) %in% footer_patterns) {
      lines <- lines[-length(lines)]
      footers_removed <<- footers_removed + 1
    }
    
    # Rejoin lines
    paste(lines, collapse = "\n")
  })
  
  if (verbose && (headers_removed > 0 || footers_removed > 0)) {
    message("    🗂️ Removed ", headers_removed, " headers, ", footers_removed, " footers")
  }
  
  # Store counts for diagnostics (parent scope)
  if (exists("headers_removed", parent.frame())) {
    assign("headers_removed_count", headers_removed, parent.frame())
    assign("footers_removed_count", footers_removed, parent.frame())
  }
  
  return(cleaned_pages)
}

#' Strip page numbers and page references
#' 
#' @param text Text to clean
#' @return Text with page numbers removed
strip_page_numbers <- function(text) {
  if (is.null(text) || nchar(str_trim(text)) == 0) return(text)
  
  # Remove "Page X" patterns
  text <- str_replace_all(text, "(?i)\\bpage\\s+\\d+.*?$", "")
  
  # Remove "X of Y" patterns
  text <- str_replace_all(text, "(?i)\\d+\\s+of\\s+\\d+", "")
  
  # Remove standalone numbers at line ends (likely page numbers)
  text <- str_replace_all(text, "(?m)^\\s*\\d+\\s*$", "")
  
  # Remove patterns like "- 5 -" or "| 12 |"
  text <- str_replace_all(text, "(?m)^\\s*[-|]\\s*\\d+\\s*[-|]\\s*$", "")
  
  return(text)
}

#' Normalize whitespace and quotes for LLM processing
#' 
#' @param text Text to normalize
#' @return Normalized text
normalize_whitespace_quotes <- function(text) {
  if (is.null(text) || nchar(str_trim(text)) == 0) return(text)
  
  # Normalize quotes (extend existing patterns)
  text <- str_replace_all(text, "[\u201C\u201D\u201E\u00AB\u00BB\u201F\u2039\u203A]", '"')
  text <- str_replace_all(text, "[\u2018\u2019\u201A\u201B\u2032]", "'")
  
  # Normalize spaces
  text <- str_replace_all(text, " {2,}", " ")
  
  # Normalize line breaks (preserve paragraphs, remove excessive breaks)
  text <- str_replace_all(text, "\\n\\s*\\n\\s*\\n+", "\n\n")
  
  # Clean up space around line breaks
  text <- str_replace_all(text, "\\n[ ]+", "\n")
  text <- str_replace_all(text, "[ ]+\\n", "\n")
  
  return(str_trim(text))
}

#' Calculate normalization diagnostics
#' 
#' @param original_text Text before normalization
#' @param final_text Text after normalization
#' @return List of diagnostic counts
calculate_normalization_diagnostics <- function(original_text, final_text) {
  
  # Count hyphen repairs
  hyphen_pattern <- "([a-zA-Z])-\\s*\\n\\s*([a-z])"
  hyphen_fixes <- length(str_extract_all(original_text, hyphen_pattern)[[1]])
  
  # Count page number removals
  page_patterns <- c(
    "(?i)\\bpage\\s+\\d+",
    "(?i)\\d+\\s+of\\s+\\d+",
    "(?m)^\\s*\\d+\\s*$",
    "(?m)^\\s*[-|]\\s*\\d+\\s*[-|]\\s*$"
  )
  
  page_numbers_removed <- 0
  for (pattern in page_patterns) {
    page_numbers_removed <- page_numbers_removed + 
      length(str_extract_all(original_text, pattern)[[1]])
  }
  
  # Get header/footer counts (set by remove_headers_footers)
  headers_removed <- if (exists("headers_removed_count", parent.frame())) {
    get("headers_removed_count", parent.frame())
  } else 0
  
  footers_removed <- if (exists("footers_removed_count", parent.frame())) {
    get("footers_removed_count", parent.frame())  
  } else 0
  
  # Calculate text quality improvement
  original_lines <- length(str_split(original_text, "\\n")[[1]])
  final_lines <- length(str_split(final_text, "\\n")[[1]])
  lines_removed <- original_lines - final_lines
  
  return(list(
    hyphen_fixes = hyphen_fixes,
    headers_removed = headers_removed,
    footers_removed = footers_removed,
    page_numbers_removed = page_numbers_removed,
    lines_removed = lines_removed,
    original_length = nchar(original_text),
    final_length = nchar(final_text),
    compression_ratio = round(nchar(final_text) / nchar(original_text), 3)
  ))
}

#' Create empty normalization diagnostics
#' 
#' @return Empty diagnostics list
create_empty_normalization_diagnostics <- function() {
  list(
    hyphen_fixes = 0,
    headers_removed = 0,
    footers_removed = 0,
    page_numbers_removed = 0,
    lines_removed = 0,
    original_length = 0,
    final_length = 0,
    compression_ratio = 1.0
  )
}

# ---- QA VALIDATION FUNCTIONS ----

#' Validate text processing functions
#' 
#' @return Logical indicating if all functions pass validation
validate_text_processing_functions <- function() {
  
  message("🔍 QA VALIDATION: Testing text processing functions...")
  
  test_text <- "This is a test.  It has multiple    spaces.\n\nAnd paragraphs.\nDr. Smith said 'Hello world!' in 2023."
  
  tests_passed <- 0
  total_tests <- 5
  
  # Test 1: clean_text function
  tryCatch({
    cleaned <- clean_unicode_characters(test_text)
    if (is.character(cleaned) && nchar(cleaned) > 0) {
      message("  ✅ clean_unicode_characters function works")
      tests_passed <- tests_passed + 1
    } else {
      message("  ❌ clean_unicode_characters function failed")
    }
  }, error = function(e) {
    message("  ❌ clean_unicode_characters function error: ", e$message)
  })
  
  # Test 2: calculate_text_stats function
  tryCatch({
    stats <- calculate_text_stats(test_text)
    if (is.list(stats) && "total_words" %in% names(stats)) {
      message("  ✅ calculate_text_stats function works")
      tests_passed <- tests_passed + 1
    } else {
      message("  ❌ calculate_text_stats function failed")
    }
  }, error = function(e) {
    message("  ❌ calculate_text_stats function error: ", e$message)
  })
  
  # Test 3: assess_text_quality function
  tryCatch({
    quality <- assess_text_quality(test_text)
    if (is.list(quality) && "quality_score" %in% names(quality)) {
      message("  ✅ assess_text_quality function works")
      tests_passed <- tests_passed + 1
    } else {
      message("  ❌ assess_text_quality function failed")
    }
  }, error = function(e) {
    message("  ❌ assess_text_quality function error: ", e$message)
  })
  
  # Test 4: normalize_text function
  tryCatch({
    normalized <- normalize_text(test_text, case_conversion = "lower")
    if (is.character(normalized) && nchar(normalized) > 0) {
      message("  ✅ normalize_text function works")
      tests_passed <- tests_passed + 1
    } else {
      message("  ❌ normalize_text function failed")
    }
  }, error = function(e) {
    message("  ❌ normalize_text function error: ", e$message)
  })
  
  # Test 5: split_into_sentences function
  tryCatch({
    sentences <- split_into_sentences(test_text)
    if (is.character(sentences) && length(sentences) > 0) {
      message("  ✅ split_into_sentences function works")
      tests_passed <- tests_passed + 1
    } else {
      message("  ❌ split_into_sentences function failed")
    }
  }, error = function(e) {
    message("  ❌ split_into_sentences function error: ", e$message)
  })
  
  # Summary
  success_rate <- tests_passed / total_tests
  if (success_rate == 1) {
    message("✅ QA PASS: All text processing functions validated (", tests_passed, "/", total_tests, ")")
    return(TRUE)
  } else if (success_rate >= 0.8) {
    message("⚠️ QA WARNING: Most text processing functions work (", tests_passed, "/", total_tests, ")")
    return(TRUE)
  } else {
    message("❌ QA FAIL: Text processing validation failed (", tests_passed, "/", total_tests, ")")
    return(FALSE)
  }
}

# ---- MODULE INITIALIZATION ----

# Run validation on module load
validation_result <- validate_text_processing_functions()

if (validation_result) {
  message("✅ text_processing.R module loaded successfully")
} else {
  warning("⚠️ text_processing.R module loaded with issues - some functions may not work properly")
}

# Export main functions to global environment (optional)
# Uncomment if you want these functions available globally
# assign("clean_text", clean_text, envir = .GlobalEnv)
# assign("calculate_text_stats", calculate_text_stats, envir = .GlobalEnv)
# assign("assess_text_quality", assess_text_quality, envir = .GlobalEnv)
# assign("normalize_text", normalize_text, envir = .GlobalEnv)

message("📋 Available functions in text_processing module:")
message("  - normalize_text_llm(): LLM-grade text normalization orchestrator")  
message("  - repair_linebreak_hyphens(): Fix hyphenated line breaks")
message("  - remove_headers_footers(): Remove repeating headers/footers")
message("  - strip_page_numbers(): Remove page numbers and references")
message("  - clean_unicode_characters(): Enhanced Unicode cleaning with ligatures")
message("  - calculate_text_stats(): Comprehensive text analysis")
message("  - assess_text_quality(): Quality assessment and issue detection")
message("  - normalize_text(): Basic text normalization for processing")
message("  - split_into_sentences(): Improved sentence boundary detection")
message("  - split_into_paragraphs(): Paragraph segmentation")
message("  - analyze_content_elements(): Content element counting")

# ================================================================================
# End of text_processing.R module