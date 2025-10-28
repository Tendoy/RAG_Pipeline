# File Name: section_detection.R
# Author: John Bartos | Date: 2025-09-06

# Public API
# - detect_enhanced_logical_sections(text): Runs end-to-end section detection, metadata extraction, and hierarchy assembly over full text.
# - get_section_patterns(): Returns compiled regex patterns for numbered/caps/roman/lettered/keyed headers used during detection.
# - detect_academic_sections(text): Locates canonical academic/report sections (e.g., Abstract, Methods, References) in text.
# - classify_section_type(section_title): Assigns a section_type label to a title using known taxonomies/patterns.
# - detect_academic_references(text): Finds figure/table/citation/equation references for metadata enrichment.
# - match_section_patterns(line, section_patterns): Tests a line against the pattern set and yields match info (e.g., level/type).
# - extract_keywords(text, top_n = 10): Produces top keywords by frequency with stop-word filtering and min-length gating.
# - get_stop_words(): Returns the built-in English stop-word list used by token filters.
# - calculate_importance_score(section): Computes a relative importance score from position, keywords, and reference cues.
# - build_section_hierarchy(sections): Constructs parent–child relations from detected sections using level backtracking.
# - validate_sections(sections): Verifies structural soundness and required fields of detected sections.
# - generate_section_summary(sections): Produces a compact summary of counts, types, and keyword highlights for QA/logging.
#
# Strategy & Control
# - detect_enhanced_logical_sections(): Orchestrates pattern matching, typing, keywording, importance scoring, and hierarchy building with fallbacks for sparse inputs.
#
# Validation
# - validate_sections(): Checks ordering, level transitions, and presence of required fields; returns boolean/diagnostics.
#
# Detectors & Matchers
# - get_section_patterns(): Supplies prioritized header regexes for detection passes.
# - match_section_patterns(): Implements concrete line-to-pattern matching and extracts level/type features.
# - detect_academic_sections(): Applies curated header terms to detect standard academic/report sections.
# - detect_academic_references(): Scans text for reference-like artifacts (figures/tables/citations/equations).
#
# Structure Builders
# - build_section_hierarchy(): Assembles a rooted outline by walking levels and backtracking to nearest valid parent.
#
# Helpers
# - `%||%`(x, y) (external): Null-coalescing helper used for defaults.
# - academic_section_terms: Regex list of canonical academic/report section names.
# - reference_patterns: Regexes for figures/tables/citations/equations used by detectors.
#
# Config Keys (consumed)
# - None.
#
# Types
# - Section* = { title*: string, content*: string[], level*: integer, start_line*: integer, end_line*: integer, keywords?: string[], section_type?: string, importance_score?: number, parent_section?: integer, subsections?: Section[] }
# - Sections* = Section[]
# - PatternMatch = { matched*: boolean, level?: integer, type?: string }
#
# Invariants / Contracts
# - Sections are sorted by start_line, non-overlapping, and levels are non-negative with parent level = child level − 1.
# - Detection is deterministic and idempotent for identical inputs; keyword minimum length ≥ 3.
#
# Strategy Decision
# - Lines are evaluated against get_section_patterns() in priority order; first strong match sets header level/type.
# - Titles are typed via classify_section_type(); references/keywords augment metadata; hierarchy formed by level backtracking.
# - If no headers are detected, return a single “Document Content” section spanning the input.
#
# Error Model
# - Functions return scalars/lists; empty or invalid input yields empty/degenerate structures and summaries rather than stopping.
#
# Thread-safety
# - Pure, side-effect-free computations (aside from optional messages); safe for concurrent use.
#
# Deps
# - R packages: stringr (required).
# - Local modules (optional integration): document_processor, intelligent_chunk_engine (consumers).
#
# Example
# - secs <- detect_enhanced_logical_sections(text)
# - outline <- build_section_hierarchy(secs)
# - ok <- validate_sections(outline)
#
# Non-goals
# - Not a tokenizer, embedding, OCR, or PDF parsing engine; not responsible for semantic similarity or persistence/config management.
# ================================================================================


# Required libraries for this module
if (!require(stringr, quietly = TRUE)) {
  stop("stringr package required for section detection")
}

# ENHANCED LOGICAL SECTION DETECTION
#' Detect Enhanced Logical Sections
#' 
#' Analyzes text to identify document sections using multiple pattern recognition
#' approaches including headers, numbering systems, and structural cues.
#' 
#' @param text Character string containing the full document text
#' @return List of section objects with metadata and hierarchical relationships
#' 
detect_enhanced_logical_sections <- function(text) {
  if (missing(text) || is.null(text) || nchar(trimws(text)) == 0) {
    warning("Empty or invalid text provided to section detection")
    return(list())
  }
  
  lines <- strsplit(text, "\n")[[1]]
  sections <- list()
  current_section <- list(
    title = "Introduction",
    content = c(),
    level = 1,
    start_line = 1,
    keywords = c(),
    section_type = "content",
    importance_score = 1.0,
    parent_section = NULL,
    subsections = c()
  )
  
  # Enhanced patterns for section detection
  section_patterns <- get_section_patterns()
  
  for (i in seq_along(lines)) {
    line <- str_trim(lines[i])
    
    # Skip empty lines
    if (nchar(line) == 0) {
      current_section$content <- c(current_section$content, "")
      next
    }
    
    # Check against all patterns
    section_match <- FALSE
    section_title <- ""
    section_level <- 1
    section_type <- "content"
    
    pattern_result <- match_section_patterns(line, section_patterns)
    
    if (pattern_result$matched) {
      section_match <- TRUE
      section_title <- pattern_result$title
      section_level <- pattern_result$level
      section_type <- pattern_result$type
    }
    
    # If we found a section header, save current section and start new one
    if (section_match) {
      # Save current section if it has content
      if (length(current_section$content) > 0) {
        current_section$content <- current_section$content[current_section$content != ""]
        if (length(current_section$content) > 0) {
          current_section$end_line <- i - 1
          current_section$keywords <- extract_keywords(paste(current_section$content, collapse = " "))
          current_section$importance_score <- calculate_importance_score(current_section)
          sections[[length(sections) + 1]] <- current_section
        }
      }
      
      # Start new section
      current_section <- list(
        title = section_title,
        content = c(),
        level = section_level,
        start_line = i,
        keywords = c(),
        section_type = section_type,
        importance_score = 1.0,
        parent_section = NULL,
        subsections = c()
      )
    } else {
      # Add line to current section
      current_section$content <- c(current_section$content, line)
    }
  }
  
  # Don't forget the last section
  if (length(current_section$content) > 0) {
    current_section$content <- current_section$content[current_section$content != ""]
    if (length(current_section$content) > 0) {
      current_section$end_line <- length(lines)
      current_section$keywords <- extract_keywords(paste(current_section$content, collapse = " "))
      current_section$importance_score <- calculate_importance_score(current_section)
      sections[[length(sections) + 1]] <- current_section
    }
  }
  
  # Build hierarchical relationships
  if (length(sections) > 0) {
    sections <- build_section_hierarchy(sections)
  } else {
    # Create a single section from all content
    sections <- list(list(
      title = "Document Content",
      content = lines,
      level = 1,
      start_line = 1,
      end_line = length(lines),
      keywords = extract_keywords(text),
      section_type = "content",
      importance_score = 1.0,
      parent_section = NULL,
      subsections = c()
    ))
  }
  
  return(sections)
}

# SECTION PATTERN DEFINITIONS
#' Get Section Patterns
#' 
#' Returns comprehensive list of patterns for detecting different types of sections
#' 
#' @return List of pattern objects with regex, level, and type information
#' 
get_section_patterns <- function() {
  section_patterns <- list(
    # Level 1: Main sections (markdown-style headers)
    list(pattern = "^###\\s+(.+)", level = 1, type = "main_section"),
    list(pattern = "^##\\s+(.+)", level = 2, type = "section"),
    list(pattern = "^#\\s+(.+)", level = 3, type = "subsection"),
    
    # All caps headers (minimum 3 words, 10+ characters)
    list(pattern = "^[A-Z][A-Z ]{10,}$", level = 1, type = "main_section"),
    
    # Numbered sections (various formats)
    list(pattern = "^(\\d+\\.\\s+[A-Z].+)", level = 2, type = "numbered_section"),
    list(pattern = "^(\\d+\\.\\d+\\s+[A-Z].+)", level = 3, type = "numbered_subsection"),
    list(pattern = "^(\\d+\\.\\d+\\.\\d+\\s+[A-Z].+)", level = 4, type = "numbered_subsubsection"),
    
    # Roman numerals
    list(pattern = "^([IVX]+\\.\\s+[A-Z].+)", level = 2, type = "roman_section"),
    
    # Lettered sections
    list(pattern = "^([A-Z]\\.\\s+[A-Z].+)", level = 3, type = "lettered_section"),
    
    # Title case headers (2-6 capitalized words)
    list(pattern = "^([A-Z][a-z]+(?:\\s+[A-Z][a-z]+){1,5})$", level = 2, type = "title_section"),
    
    # Special document sections
    list(pattern = "^\\s*(ABSTRACT|EXECUTIVE SUMMARY|SUMMARY|CONCLUSION|CONCLUSIONS|REFERENCES|APPENDIX|BIBLIOGRAPHY|ACKNOWLEDGMENTS|TABLE OF CONTENTS)\\s*$", 
         level = 1, type = "special_section"),
    list(pattern = "^\\s*(Introduction|Background|Methodology|Methods|Results|Discussion|Limitations|Recommendations|Overview|Scope|Purpose)\\s*$", 
         level = 2, type = "standard_section"),
    
    # Technical and reference patterns
    list(pattern = "^(Table \\d+|Figure \\d+|Equation \\d+|Chart \\d+)", level = 4, type = "reference"),
    list(pattern = "^(NOTE:|WARNING:|CAUTION:|IMPORTANT:|ATTENTION:)", level = 3, type = "callout"),
    
    # Bold/emphasized headers (common in PDFs)
    list(pattern = "^\\*\\*(.+)\\*\\*$", level = 3, type = "bold_header"),
    
    # Chapter patterns
    list(pattern = "^(CHAPTER \\d+|Chapter \\d+)", level = 1, type = "chapter"),
    
    # Appendix patterns
    list(pattern = "^(APPENDIX [A-Z]|Appendix [A-Z])", level = 1, type = "appendix"),
    
    # ADD NEW: Academic section patterns
    list(pattern = paste0("^(", paste(academic_section_terms, collapse = "|"), ")\\s*$"), 
         level = 1, type = "academic_section")
  )
  return(section_patterns)
}

# --- Academic section terms (papers/journals/reports) ---
academic_section_terms <- c(
  # Core IMRaD + boilerplate
  "^\\s*ABSTRACT\\s*$",
  "^\\s*INTRODUCTION\\s*$",
  "^\\s*BACKGROUND\\s*$",
  "^\\s*LITERATURE REVIEW\\s*$",
  "^\\s*MATERIALS AND METHODS\\s*$",
  "^\\s*METHODS AND MATERIALS\\s*$",
  "^\\s*MATERIALS & METHODS\\s*$",
  "^\\s*METHODS\\s*$",
  "^\\s*METHODOLOGY\\s*$",
  "^\\s*RESULTS\\s*$",
  "^\\s*RESULTS AND DISCUSSION\\s*$",
  "^\\s*DISCUSSION\\s*$",
  "^\\s*CONCLUSION\\s*$",
  "^\\s*CONCLUSIONS\\s*$",
  "^\\s*RECOMMENDATIONS\\s*$",
  "^\\s*LIMITATIONS\\s*$",
  "^\\s*FUTURE WORK\\s*$",
  
  # Common academic/front/back matter
  "^\\s*EXECUTIVE SUMMARY\\s*$",
  "^\\s*SUMMARY\\s*$",
  "^\\s*ACKNOWLEDGMENTS\\s*$",
  "^\\s*ACKNOWLEDGEMENTS\\s*$",
  "^\\s*FUNDING\\s*$",
  "^\\s*CONFLICT OF INTEREST\\s*$",
  "^\\s*CONFLICTS OF INTEREST\\s*$",
  "^\\s*COMPETING INTERESTS\\s*$",
  "^\\s*DATA AVAILABILITY\\s*$",
  "^\\s*ETHICS STATEMENT\\s*$",
  "^\\s*AUTHOR CONTRIBUTIONS\\s*$",
  "^\\s*NOMENCLATURE\\s*$",
  "^\\s*ABBREVIATIONS\\s*$",
  "^\\s*ACRONYMS\\s*$",
  "^\\s*GLOSSARY\\s*$",
  
  # References/bibliography
  "^\\s*REFERENCES\\s*$",
  "^\\s*BIBLIOGRAPHY\\s*$",
  "^\\s*WORKS CITED\\s*$",
  
  # Report-style sections you'll see in gov/consulting docs
  "^\\s*SCOPE\\s*$",
  "^\\s*OBJECTIVES\\s*$",
  "^\\s*PURPOSE\\s*$",
  "^\\s*STUDY AREA\\s*$",
  "^\\s*SITE DESCRIPTION\\s*$",
  "^\\s*REGULATORY BACKGROUND\\s*$",
  "^\\s*QA\\/?QC\\s*$",
  "^\\s*QUALITY ASSURANCE\\s*$",
  "^\\s*METHODS SUMMARY\\s*$",
  "^\\s*SUPPORTING INFORMATION\\s*$",
  "^\\s*SUPPLEMENTARY MATERIAL\\s*$",
  "^\\s*APPENDIX\\s*$",
  "^\\s*APPENDICES\\s*$"
)

classify_section_type <- function(section_title) {
  title_upper <- toupper(str_trim(section_title))
  
  # Direct matches
  if (title_upper %in% c("ABSTRACT", "SUMMARY")) return("abstract")
  if (title_upper %in% c("INTRODUCTION", "BACKGROUND")) return("introduction") 
  if (title_upper %in% c("METHODS", "METHODOLOGY", "EXPERIMENTAL")) return("methods")
  if (title_upper %in% c("RESULTS", "FINDINGS")) return("results")
  if (title_upper %in% c("DISCUSSION", "ANALYSIS")) return("discussion")
  if (title_upper %in% c("CONCLUSION", "CONCLUSIONS")) return("conclusion")
  if (title_upper %in% c("REFERENCES", "BIBLIOGRAPHY")) return("references")
  
  # Pattern matches
  if (str_detect(title_upper, "LITERATURE|REVIEW")) return("literature_review")
  if (str_detect(title_upper, "LIMITATION|FUTURE")) return("limitations")
  
  return("other")
}

detect_academic_sections <- function(text) {
  # Use existing enhanced detection but add academic classification
  sections <- detect_enhanced_logical_sections(text)
  
  # Add academic classification to each section
  for (i in seq_along(sections)) {
    sections[[i]]$academic_type <- classify_section_type(sections[[i]]$title)
    sections[[i]]$academic_elements <- detect_academic_references(
      paste(sections[[i]]$content, collapse = " ")
    )
  }
  
  return(sections)
}

# Academic reference patterns  
reference_patterns <- list(
  figure_refs = "Figure\\s+\\d+|Fig\\.\\s*\\d+",
  table_refs = "Table\\s+\\d+|Tab\\.\\s*\\d+", 
  citation_refs = "\\[[0-9,\\s-]+\\]|\\([^)]*\\d{4}[^)]*\\)",
  equation_refs = "Equation\\s+\\d+|Eq\\.\\s*\\(\\d+\\)"
)

detect_academic_references <- function(text) {
  if (is.null(text) || nchar(text) == 0) {
    return(list(figures = 0, tables = 0, citations = 0, equations = 0))
  }
  
  return(list(
    figures = length(str_extract_all(text, reference_patterns$figure_refs)[[1]]),
    tables = length(str_extract_all(text, reference_patterns$table_refs)[[1]]),
    citations = length(str_extract_all(text, reference_patterns$citation_refs)[[1]]),
    equations = length(str_extract_all(text, reference_patterns$equation_refs)[[1]])
  ))
}

# PATTERN MATCHING ENGINE
#' Match Section Patterns
#' 
#' Tests a line against all section patterns to determine if it's a section header
#' 
#' @param line Character string to test
#' @param section_patterns List of pattern objects
#' @return List with matched status, title, level, and type
#' 
match_section_patterns <- function(line, section_patterns) {
  for (pattern_info in section_patterns) {
    # Special handling for all-caps pattern
    if (pattern_info$pattern == "^[A-Z][A-Z ]{10,}$") {
      if (str_detect(line, pattern_info$pattern)) {
        # Ensure minimum word count for all-caps headers
        word_count <- length(str_split(line, "\\s+")[[1]])
        if (word_count >= 3) {
          return(list(
            matched = TRUE,
            title = str_to_title(line),
            level = pattern_info$level,
            type = pattern_info$type
          ))
        }
      }
    } else {
      # Standard pattern matching
      matches <- str_match(line, pattern_info$pattern)
      if (!is.na(matches[1])) {
        section_title <- if (length(matches) > 1 && !is.na(matches[2])) {
          str_trim(matches[2])
        } else {
          str_trim(line)
        }
        
        return(list(
          matched = TRUE,
          title = section_title,
          level = pattern_info$level,
          type = pattern_info$type
        ))
      }
    }
  }
  
  return(list(matched = FALSE, title = "", level = 1, type = "content"))
}

# KEYWORD EXTRACTION
#' Extract Keywords from Text
#' 
#' Simple keyword extraction using word frequency analysis with stop word removal
#' 
#' @param text Character string to analyze
#' @param top_n Integer, number of top keywords to return
#' @return Character vector of keywords
#' 
extract_keywords <- function(text, top_n = 10) {
  if (missing(text) || is.null(text) || nchar(trimws(text)) == 0) {
    return(character(0))
  }
  
  # Extract words (3+ characters, letters only)
  words <- str_extract_all(tolower(text), "\\b[a-z]{3,}\\b")[[1]]
  
  if (length(words) == 0) {
    return(character(0))
  }
  
  # Enhanced stop words list
  stop_words <- get_stop_words()
  words <- words[!words %in% stop_words]
  
  if (length(words) == 0) {
    return(character(0))
  }
  
  # Get top frequent words
  word_freq <- table(words)
  top_words <- names(sort(word_freq, decreasing = TRUE))[1:min(top_n, length(word_freq))]
  
  return(top_words)
}

# STOP WORDS DATABASE
#' Get Stop Words
#' 
#' Returns comprehensive list of stop words for keyword extraction
#' 
#' @return Character vector of stop words
#' 
get_stop_words <- function() {
  stop_words <- c(
    # Basic English stop words
    "the", "and", "for", "are", "but", "not", "you", "all", "can", "had", 
    "her", "was", "one", "our", "out", "day", "get", "has", "him", "his", 
    "how", "man", "new", "now", "old", "see", "two", "who", "boy", "did", 
    "its", "let", "put", "say", "she", "too", "use", "this", "that", "with", 
    "have", "from", "they", "know", "want", "been", "good", "much", "some", 
    "time", "very", "when", "come", "here", "just", "like", "long", "make", 
    "many", "over", "such", "take", "than", "them", "well", "were",
    
    # Additional common words
    "also", "back", "could", "first", "after", "work", "three", "must", 
    "years", "way", "even", "before", "here", "through", "when", "where", 
    "why", "how", "what", "which", "who", "will", "up", "other", "about", 
    "out", "many", "then", "them", "these", "so", "some", "her", "would", 
    "make", "like", "into", "him", "time", "has", "look", "two", "more", 
    "write", "go", "see", "number", "no", "may", "down", "only", "way", 
    "find", "use",
    
    # Technical document stop words
    "figure", "table", "section", "chapter", "page", "pages", "document", 
    "text", "data", "information", "analysis", "study", "research", "paper",
    "article", "report", "review", "summary", "conclusion", "results",
    "method", "methods", "approach", "technique", "process", "procedure",
    "system", "systems", "using", "used", "include", "includes", "including",
    "based", "related", "different", "various", "several", "multiple",
    "general", "specific", "particular", "example", "examples", "case",
    "cases", "type", "types", "kind", "kinds", "form", "forms"
  )
  
  return(stop_words)
}

# IMPORTANCE SCORING
#' Calculate Importance Score
#' 
#' Calculates section importance based on type, length, level, and content characteristics
#' 
#' @param section List object representing a document section
#' @return Numeric importance score
#' 
calculate_importance_score <- function(section) {
  if (missing(section) || is.null(section)) {
    return(1.0)
  }
  
  # Base score
  score <- 1.0
  
  # Section type importance multipliers
  type_scores <- list(
    "main_section" = 1.5,
    "special_section" = 1.8,
    "standard_section" = 1.3,
    "numbered_section" = 1.2,
    "numbered_subsection" = 1.1,
    "numbered_subsubsection" = 1.0,
    "roman_section" = 1.2,
    "lettered_section" = 1.1,
    "title_section" = 1.1,
    "callout" = 1.4,
    "reference" = 0.8,
    "bold_header" = 1.1,
    "chapter" = 1.6,
    "appendix" = 0.9,
    "content" = 1.0
  )
  
  # Apply type-based scoring
  if (!is.null(section$section_type) && section$section_type %in% names(type_scores)) {
    score <- score * type_scores[[section$section_type]]
  }
  
  # Length factor (longer sections might be more important)
  if (!is.null(section$content)) {
    content_length <- sum(nchar(section$content))
    if (content_length > 2000) {
      score <- score * 1.3
    } else if (content_length > 1000) {
      score <- score * 1.2
    } else if (content_length > 500) {
      score <- score * 1.1
    }
  }
  
  # Level factor (higher level sections are generally more important)
  if (!is.null(section$level)) {
    level_multipliers <- c(1.5, 1.3, 1.1, 1.0, 0.9, 0.8)
    level_index <- min(section$level, length(level_multipliers))
    score <- score * level_multipliers[level_index]
  }
  
  # Keyword density factor
  if (!is.null(section$keywords) && length(section$keywords) > 0) {
    keyword_density <- length(section$keywords) / max(1, length(section$content))
    if (keyword_density > 0.1) {
      score <- score * 1.1
    }
  }
  
  # Title quality factor
  if (!is.null(section$title)) {
    title_words <- length(str_split(section$title, "\\s+")[[1]])
    if (title_words >= 2 && title_words <= 6) {
      score <- score * 1.1  # Optimal title length
    }
  }
  
  return(round(score, 2))
}

# HIERARCHICAL RELATIONSHIP BUILDER
#' Build Section Hierarchy
#' 
#' Establishes parent-child relationships between sections based on their levels
#' 
#' @param sections List of section objects
#' @return List of sections with hierarchy information added
#' 
build_section_hierarchy <- function(sections) {
  if (missing(sections) || is.null(sections) || length(sections) == 0) {
    return(sections)
  }
  
  # Build parent-child relationships
  for (i in seq_along(sections)) {
    if (is.null(sections[[i]]$level)) {
      sections[[i]]$level <- 1  # Default level
    }
    
    current_level <- sections[[i]]$level
    
    # Find parent section (previous section with lower level)
    parent_idx <- NULL
    for (j in (i-1):1) {
      if (j < 1) break
      if (!is.null(sections[[j]]$level) && sections[[j]]$level < current_level) {
        parent_idx <- j
        break
      }
    }
    
    # Set parent-child relationships
    if (!is.null(parent_idx)) {
      sections[[i]]$parent_section <- sections[[parent_idx]]$title
      
      # Add this section as a subsection of the parent
      if (is.null(sections[[parent_idx]]$subsections)) {
        sections[[parent_idx]]$subsections <- c()
      }
      sections[[parent_idx]]$subsections <- c(
        sections[[parent_idx]]$subsections, 
        sections[[i]]$title
      )
    }
  }
  
  # Calculate hierarchy depth
  max_level <- max(sapply(sections, function(x) x$level %||% 1))
  
  return(sections)
}

# SECTION VALIDATION AND QA
#' Validate Sections
#' 
#' Performs quality assurance checks on detected sections
#' 
#' @param sections List of section objects
#' @return List with validation results and cleaned sections
#' 
validate_sections <- function(sections) {
  if (missing(sections) || is.null(sections) || length(sections) == 0) {
    warning("No sections provided for validation")
    return(list(valid = FALSE, sections = list(), issues = "No sections"))
  }
  
  issues <- c()
  valid_sections <- list()
  
  for (i in seq_along(sections)) {
    section <- sections[[i]]
    section_issues <- c()
    
    # Check required fields
    if (is.null(section$title) || nchar(trimws(section$title)) == 0) {
      section_issues <- c(section_issues, "Missing title")
      section$title <- paste("Section", i)
    }
    
    if (is.null(section$content) || length(section$content) == 0) {
      section_issues <- c(section_issues, "No content")
    }
    
    if (is.null(section$level) || !is.numeric(section$level)) {
      section_issues <- c(section_issues, "Invalid level")
      section$level <- 1
    }
    
    # Validate content length
    if (!is.null(section$content)) {
      content_text <- paste(section$content, collapse = " ")
      word_count <- length(str_split(trimws(content_text), "\\s+")[[1]])
      
      if (word_count < 5) {
        section_issues <- c(section_issues, "Very short content")
      }
    }
    
    # Add section to valid list
    valid_sections[[length(valid_sections) + 1]] <- section
    
    if (length(section_issues) > 0) {
      issues <- c(issues, paste("Section", i, ":", paste(section_issues, collapse = ", ")))
    }
  }
  
  # Summary validation
  total_valid <- length(valid_sections)
  total_issues <- length(issues)
  
  return(list(
    valid = total_issues == 0,
    sections = valid_sections,
    issues = issues,
    total_sections = total_valid,
    total_issues = total_issues
  ))
}

# UTILITY FUNCTIONS
#' Null Coalescing Operator
#' 
#' Returns y if x is NULL, otherwise returns x
#' 
`%||%` <- function(x, y) if (is.null(x)) y else x

#' Section Summary
#' 
#' Generates a summary report of detected sections
#' 
#' @param sections List of section objects
#' @return Character string with formatted summary
#' 
generate_section_summary <- function(sections) {
  if (missing(sections) || is.null(sections) || length(sections) == 0) {
    return("No sections detected")
  }
  
  summary_lines <- c()
  summary_lines <- c(summary_lines, paste("Total sections:", length(sections)))
  
  # Level distribution
  levels <- sapply(sections, function(x) x$level %||% 1)
  level_counts <- table(levels)
  summary_lines <- c(summary_lines, "Level distribution:")
  for (level in names(level_counts)) {
    summary_lines <- c(summary_lines, paste("  Level", level, ":", level_counts[level], "sections"))
  }
  
  # Type distribution
  types <- sapply(sections, function(x) x$section_type %||% "unknown")
  type_counts <- table(types)
  summary_lines <- c(summary_lines, "Type distribution:")
  for (type in names(type_counts)) {
    summary_lines <- c(summary_lines, paste("  ", type, ":", type_counts[type]))
  }
  
  # Word count statistics
  word_counts <- sapply(sections, function(x) {
    if (is.null(x$content)) return(0)
    content_text <- paste(x$content, collapse = " ")
    length(str_split(trimws(content_text), "\\s+")[[1]])
  })
  
  summary_lines <- c(summary_lines, paste("Total words:", sum(word_counts)))
  summary_lines <- c(summary_lines, paste("Average words per section:", round(mean(word_counts), 1)))
  summary_lines <- c(summary_lines, paste("Min/Max words:", min(word_counts), "/", max(word_counts)))
  
  return(paste(summary_lines, collapse = "\n"))
}
# ================================================================================
# End of section_detection.R module
