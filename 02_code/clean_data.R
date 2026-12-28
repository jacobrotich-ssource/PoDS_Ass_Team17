# Task 3 - Path of Exile review cleaning
# Run from the project root: source("02_code/clean_data.R", encoding = "UTF-8")
# Outputs: 01_data/processed/reviews_final.RData and reviews_final.csv.
# review: original Steam review, untouched
# review_clean: ASCII dictionary text, with gaming-word protection
# review_api: lightly cleaned text for RoBERTa
# review_sentiment: enhanced text for optional sensitivity analysis
#
# stringi/stringr: Unicode and regex; tm: stopwords; hunspell: spell checking.
required_packages <- c("stringi", "stringr", "tm", "hunspell")
missing_packages <- required_packages[!vapply(required_packages, requireNamespace,
                                             logical(1), quietly = TRUE)]
if (length(missing_packages))
  stop("Install required packages first: ", paste(missing_packages, collapse = ", "))

library(stringi)
library(stringr)

# Exercise 6 asks us to consider whether Hunspell rejects valid gaming terms.
# TRUE retains the vetted gaming words; FALSE uses unmodified Hunspell filtering.
# Both modes use similar required stopword list and report rejected words.
PROTECT_GAMING_TERMS <- TRUE # to keep vetted gaming words in the cleaned text
KEEP_EXTRA_WORDS <- TRUE   # to keep extra negation and intensifier words in the cleaned text
MAP_EMOJIS <- TRUE         # to map emojis to words in the cleaned text, emojis scored in dict folder
# Set FUNCTIONS_ONLY <- TRUE when loading functions for tests.
RUN_PIPELINE <- !isTRUE(if (exists("FUNCTIONS_ONLY", inherits = TRUE))
                         FUNCTIONS_ONLY else FALSE)

# Accept working directories at the project root, 02_code, or 02_code/R, all possible considerations of woking path
project_root <- function() {
  candidates <- c(".", "..", "../..")
  hit <- candidates[dir.exists(file.path(candidates, "01_data")) &
                    dir.exists(file.path(candidates, "02_code"))]
  if (!length(hit)) stop("Run from the project directory containing 01_data and 02_code.")
  normalizePath(hit[1], mustWork = TRUE)
}

# Load the shared dictionary before first using its word lists or regex rules.
# Both the folder and the R filename have varied in earlier versions.
PROJECT_ROOT <- project_root()

find_resource <- function(root, candidates, required = FALSE) {
  paths <- file.path(root, candidates)
  hit <- paths[file.exists(paths) & !dir.exists(paths)]
  if (length(hit)) return(normalizePath(hit[1], mustWork = TRUE))
  if (required) stop("Required file not found. Expected one of:\n",
                     paste(paths, collapse = "\n"), call. = FALSE)
  NA_character_
}

dictionary_file <- find_resource(PROJECT_ROOT, c(
  "02_code/dictionaries.R/dictionary_words.R",
  "02_code/dictionaries.R/dictionary_words",
  "02_code/dictionaries_R/dictionary_words.R",
  "02_code/dictionaries_R/dictionary_words.r",
  "02_code/dictionaries_R/dictionary_words",
  "02_code/R/dictionaries_R/dictionary_words.R"), required = TRUE)
# Use an explicit environment so the dictionaries load identically when
# clean_data.R is sourced normally or inside test_clean_data.R.
dictionary_env <- new.env(parent = globalenv())
dictionary_env$KEEP_EXTRA_WORDS <- KEEP_EXTRA_WORDS
base::source(dictionary_file, local = dictionary_env, encoding = "UTF-8")
message("Word lists: ", dictionary_file)

required_lists <- c("protected_words", "gaming_words", "contraction_rules",
  "slang_rules", "profanity_rules", "spelling_rules", "hyphen_rules",
  "emoticon_positive", "emoticon_negative", "emoticon_neutral", "emoticon_rules",
  "emoji_labels", "emoji_groups", "known_words", "whole_words")
missing_lists <- setdiff(required_lists, ls(envir = dictionary_env, all.names = TRUE))
if (length(missing_lists))
  stop("Dictionary file is incomplete: ", dictionary_file, "\nMissing: ",
       paste(missing_lists, collapse = ", "))

# Explicit bindings avoid depending on the caller's workspace or on objects
# left over from an earlier cleaning run.
protected_words <- dictionary_env$protected_words
gaming_words <- dictionary_env$gaming_words
contraction_rules <- dictionary_env$contraction_rules
slang_rules <- dictionary_env$slang_rules
profanity_rules <- dictionary_env$profanity_rules
spelling_rules <- dictionary_env$spelling_rules
hyphen_rules <- dictionary_env$hyphen_rules
emoticon_positive <- dictionary_env$emoticon_positive
emoticon_negative <- dictionary_env$emoticon_negative
emoticon_neutral <- dictionary_env$emoticon_neutral
emoticon_rules <- dictionary_env$emoticon_rules
emoji_labels <- dictionary_env$emoji_labels
emoji_groups <- dictionary_env$emoji_groups
known_words <- dictionary_env$known_words
whole_words <- dictionary_env$whole_words

# The extra sentiment column also preserves other negations and intensifiers.
stop_words <- setdiff(c(tm::stopwords("english"), "can", "will", "shall"),
                     c(protected_words, "gg", "op", "noob", "ok", "like"))

# Read extra gaming terms only if the optional vocabulary file exists.
vocab_file <- find_resource(PROJECT_ROOT, c(
  "01_data/dictionaries/gaming_words.txt", "02_code/dictionaries_R/gaming_words.txt"))
if (!is.na(vocab_file)) {
  extra <- trimws(readLines(vocab_file, warn = FALSE, encoding = "UTF-8"))
  gaming_words <- c(gaming_words, extra[nzchar(extra) & !startsWith(extra, "#")])
}
gaming_words <- unique(stri_trans_tolower(gaming_words))
gaming_words <- gaming_words[grepl("^[a-z0-9-]+$", gaming_words)]
known_words <- unique(c(known_words, gaming_words))
is_gaming <- function(w) stri_trans_tolower(w) %in% gaming_words
english_dict <- hunspell::dictionary("en_US")

# Prefer the team's emoji.csv; the earlier filename remains supported.
emoji_file <- find_resource(PROJECT_ROOT, c(
  "01_data/dictionaries/emoji.csv",
  "01_data/dictionaries/emoji_categories.csv",
  "02_code/dictionaries_R/emoji.csv",
  "02_code/dictionaries_R/emoji_categories.csv",
  "02_code/dictionaries.R/emoji.csv",
  "02_code/dictionaries.R/emoji_categories.csv",
  "dictionaries/emoji.csv", "dictionaries/emoji_categories.csv"))
if (!is.na(emoji_file)) {
  labels <- read.csv(emoji_file, fileEncoding = "UTF-8", stringsAsFactors = FALSE,
                     colClasses = "character", check.names = FALSE)
  names(labels) <- tolower(trimws(sub("^\ufeff", "", names(labels))))
  if (all(c("emoji", "category") %in% names(labels))) {
    labels$category <- tolower(trimws(labels$category))
    labels$category[labels$category %in% c("no, flase", "no, false")] <- "no/false"
  }
  if (!all(c("emoji", "category") %in% names(labels)) ||
      anyNA(labels$emoji) || anyNA(labels$category) ||
      any(!nzchar(labels$emoji)) || any(!nzchar(labels$category)) ||
      anyDuplicated(labels$emoji))
    stop("Emoji CSV must have unique nonempty emoji and category fields: ", emoji_file)
  emoji_labels[labels$emoji] <- labels$category
  message("Emoji categories: ", emoji_file)
} else {
  message("No emoji CSV found; using labels in dictionary_words.R.")
}

positive_emoji <- c("love", "happy", "laugh", "like")
negative_emoji <- c("angry", "sad", "fear", "disgust", "disapprove", "heart-break")
# Only emotional categories become words in the enhanced text. Other meanings
# (e.g. right, no/false, hazard/stop and fire) are counted, but not assigned a polarity.
#polarity is used to map emojis to words in the cleaned text, emojis scored in dict folder
emoji_text <- c(love = "love", happy = "happy", laugh = "laugh", like = "like",
                angry = "angry", sad = "sad", fear = "fear", disgust = "disgust",
                disapprove = "disapprove", "heart-break" = "heartbreak")

negation_pattern <- "\\b(not|no|never|none|neither|nor|without|lack|lacking|absent|nothing|nobody|nowhere|hardly|barely|scarcely|unable|impossible|fail|failed|refuse|avoid|by no means)\\b"
# Intensifiers are words that amplify the sentiment of a review. They can be used to indicate strong positive or negative feelings towards a game. The intensifiers list includes common words that are often used in gaming reviews to express strong opinions.
phrases <- c("pay to win", "waste of time", "waste of money", "worth every penny",
  "quality of life", "not worth it", "highly recommended", "game of the year",
  "piece of shit", "cash grab", "skill issue", "no life")


# 3. HELPERS 
#audit environment to keep track of changes made during the cleaning process. It records the number of rows changed, the number of items changed, and any specific items that were found during each step of the cleaning process. 
#This allows for detailed tracking and reporting of the cleaning operations performed on the text data.
audit <- new.env(parent = emptyenv())
#reset_audit function initializes the audit environment, clearing any previous records and setting the number of rows to be audited. It also sets the active status of the audit based on whether a specific number of rows is provided.
reset_audit <- function(n = NULL) {
  audit$rows <- list()
  audit$items <- list()
  audit$found <- list()
  audit$n <- n
  audit$active <- !is.null(n)
}
reset_audit()

#record function updates the audit environment with information about a specific cleaning step. It records whether any rows were changed, the number of items changed, 
#and any specific items that were found during that step. This function is called after each cleaning operation to keep track of the changes made to the text data.
record <- function(step, changed, items, found = character(0)) {
  if (!isTRUE(audit$active)) return(invisible(NULL))
  stopifnot(length(changed) == audit$n)
  changed[is.na(changed)] <- FALSE
  old <- audit$rows[[step]]
  audit$rows[[step]] <- if (is.null(old)) changed else old | changed
  audit$items[[step]] <- sum(audit$items[[step]], items, na.rm = TRUE)
  invisible(NULL)
}

# Apply named rules (pattern = replacement) one after another and record them
apply_rules <- function(x, rules, step) {
  for (pattern in names(rules)) {
    if (isTRUE(audit$active)) {
      hits <- stri_extract_all_regex(x, pattern, omit_no_match = TRUE)
      n <- lengths(hits)
      record(step, n > 0, sum(n))
    }
    x <- stri_replace_all_regex(x, pattern, rules[[pattern]])
  }
  x
}

# Count the number of matches of a regex pattern in each string of a character vector.
count <- function(x, pattern) stri_count_regex(x, pattern)
squish <- function(x) stri_trim_both(stri_replace_all_regex(x, "\\s+", " "))

#then
#dictionary lookup for a vector of words, returning TRUE for known words and FALSE for unknown words. 
#It uses the Hunspell dictionary to check the spelling of each word.

# Extract ratings from the original review before cleaning. Mask links only
# during this scan, so URL path fragments are not interpreted as ratings.
extract_rating <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  x <- stri_replace_all_regex(x, "(?i)(https?://|www\\.)\\S+", " ")
  pattern <- "(?<![\\d/.+\\-])(\\d{1,2}(?:[.,]\\d+)?)\\s*/\\s*10(?![\\d/]|[.,]\\d)"
  hits <- stri_match_all_regex(x, pattern, omit_no_match = TRUE)
  vapply(hits, function(m) {
    if (!NROW(m)) return(NA_real_)
    value <- suppressWarnings(as.numeric(str_replace(m[, 2], ",", ".")))
    valid <- value[!is.na(value) & value >= 0 & value <= 10]
    if (length(valid)) valid[1] else NA_real_
  }, numeric(1), USE.NAMES = FALSE)
}

# retaining only 'not' from the supplied course stopword list~ as defied in assignment
# Other sentiment-bearing words are protected only in review_sentiment.
course_stopwords <- setdiff(tm::stopwords("english"), "not")

# Digit-containing game names need handling before the general digit rule.
# In this column we use letter-only aliases; the original and API text stay intact.
course_game_aliases <- whole_words(c( #common gaming acronyms and their expansions
  "poe\\s*2" = "poe two", "poe\\s*1" = "poe one",
  "path\\s+of\\s+exile\\s*2" = "path of exile two",
  "path\\s+of\\s+exile\\s*1" = "path of exile one",
  "diablo\\s*2" = "diablo two", "diablo\\s*3" = "diablo three",
  "diablo\\s*4" = "diablo four", "p2w" = "pay to win",
  "f2p" = "free to play", "t16" = "tier sixteen", "t17" = "tier seventeen"))

course_remove_stopwords <- function(x) {
  words <- stri_split_regex(squish(x), " ")
  vapply(words, function(w) {
    keep <- nzchar(w) & !stri_trans_tolower(w) %in% course_stopwords
    paste(w[keep], collapse = " ")
  }, character(1), USE.NAMES = FALSE)
}

# Course-style ASCII cleaning  kept separate from accent
# transliteration in the sentiment column. Replace separators by spaces so
# neighbouring words are not accidentally fused.
course_steps <- list(
  "apostrophes and encoding" = function(x) {
    x <- iconv(enc2utf8(x), "UTF-8", "UTF-8", sub = " ")
    x[is.na(x)] <- ""
    x <- decode_entities(stri_trans_nfc(x))
    x <- stri_replace_all_regex(x, "[\u2018\u2019\u201b\u02bc\u00b4]", "'")
    # Unticked Steam template lines are not the reviewer's opinion therefore they are removed. The ticked boxes are replaced by a space to avoid fusing neighbouring words.
    x <- stri_replace_all_regex(x, "(?m)^[ \\t]*\u2610[^\\r\\n\u2611\u2612]*(?=[\u2611\u2612]|$)", " ")
    stri_replace_all_regex(x, "[\u2611\u2612]", " ")
  },
  "URLs and formatting" = function(x) remove_noise(x),
  "delete non-ASCII" = function(x) {
    # Preserve the expected 'Café' -> 'Caf' behavior for Latin accents,
    # but insert a boundary for unsupported symbols/scripts, including emojis.
    x <- stri_replace_all_regex(x, "(?=[^\\x00-\\x7F])\\p{Latin}", "")
    stri_replace_all_regex(x, "[^\\x00-\\x7F]", " ")
  },
  "repeated letters" = function(x) fix_elongation(x, course = TRUE),
  "contractions" = function(x) {
    # Case-sensitive casing is not important to the rule; preserve other words.
    for (p in names(contraction_rules))
      x <- stri_replace_all_regex(x, paste0("(?i)", p), contraction_rules[[p]])
    x
  },
  "ambiguous contraction endings" = function(x)
    stri_replace_all_regex(x, "(?i)(?<=\\p{L})'(?:s|d)\\b", ""),
  "gaming aliases" = function(x) {
    for (p in names(course_game_aliases))
      x <- stri_replace_all_regex(x, paste0("(?i)", p), course_game_aliases[[p]])
    x
  },
  "delete numbers" = function(x) str_replace_all(x, "[0-9]+", " "),
  "punctuation, symbols" = function(x) {
    str_replace_all(x, "[^A-Za-z\\s]", " ")
  },
  "new lines and tabs" = function(x) str_replace_all(x, "[\\r\\n\\t]", " "),
  "extra spaces" = function(x) str_squish(x),
  "single character" = function(x) ifelse(str_length(x) == 1, "", x)
)

# Apply the course cleaning steps in order, reporting the number of rows changed at each step.
course_regex_clean <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  changed <- setNames(integer(length(course_steps)), names(course_steps))
  for (step in names(course_steps)) {
    new <- course_steps[[step]](x)
    changed[step] <- sum(new != x, na.rm = TRUE)
    x <- new
  }
  list(text = x, changed = changed)
}

# as was in exercise 6 checks the distinct original case words before lowercasing.
# The separate domain list uses case-insensitive lookup. Report both the raw
# Hunspell rejections and the actual removals after the gaming exception.
course_spell_check <- function(x, protect_gaming = PROTECT_GAMING_TERMS) {
  words <- stri_split_regex(squish(x), " ")
  tokens <- unlist(words, use.names = FALSE)
  tokens <- tokens[nzchar(tokens)]
  distinct <- unique(tokens)
  if (!length(distinct)) {
    return(list(text = rep("", length(x)), removed = character(),
                unknown = character(), protected = character()))
  }

  # Check the distinct tokens against the Hunspell dictionary. The result is a logical vector indicating which tokens are recognized as valid words.
  checked <- hunspell::hunspell_check(distinct, dict = english_dict)
  domain <- is_gaming(distinct) # Identify tokens that are gaming-related
  accepted <- distinct[checked | (protect_gaming & domain)] # Combine the checked tokens and gaming-related tokens to create a list of accepted tokens.
  unknown <- tokens[!tokens %in% distinct[checked]] # Identify tokens that are not recognized as valid words and are not gaming-related. These tokens are considered unknown.
  protected <- tokens[protect_gaming & tokens %in% distinct[!checked & domain]]
  removed <- tokens[!tokens %in% accepted]
  kept <- vapply(words, function(w) paste(w[nzchar(w) & w %in% accepted], #use vapply to iterate over the list of words and keep only those that are non-empty and present in the accepted list. The result is a character vector where each element corresponds to a cleaned review, with the accepted words joined together by spaces.
                                         collapse = " "),
                 character(1), USE.NAMES = FALSE)
  list(text = kept, removed = removed, unknown = unknown, protected = protected)
}

# Only AFTER the spelling step do we lowercase and apply the mandatory
# stopword rule. A second single-character check catches reviews made empty
# or uninformative by the final filtering.
finish_course <- function(x) {
  if (!length(x)) return(character())
  x <- course_remove_stopwords(stri_trans_tolower(x))
  ifelse(str_length(x) == 1, "", x)
}

clean_dictionary_review <- function(x, protect_gaming = PROTECT_GAMING_TERMS) {
  spelled <- course_spell_check(course_regex_clean(x)$text, protect_gaming)
  finish_course(spelled$text)
}

# builds a report of the number of rows changed at each step of the course cleaning process, as well as the number of unknown and protected words identified during the spelling check. 
#It returns a list containing the cleaned text and the report.

# Decode common entities and numeric references before stripping markup.
decode_entities <- function(x) {
  x <- apply_rules(x, c("&amp;" = "&", "&lt;" = "<", "&gt;" = ">",
    "&quot;" = "\"", "&#39;|&apos;" = "'", "&nbsp;" = " ",
    "&eacute;" = "\u00e9", "&Eacute;" = "\u00c9", "&agrave;" = "\u00e0",
    "&ouml;" = "\u00f6", "&uuml;" = "\u00fc", "&ntilde;" = "\u00f1",
    "&rsquo;|&lsquo;" = "'", "&mdash;|&ndash;" = "-", "&hellip;" = "..."),
    "HTML entities")
  entities <- unique(unlist(stri_extract_all_regex(
    x, "&#(?:[xX][0-9a-fA-F]+|[0-9]+);", omit_no_match = TRUE)))
  for (entity in entities) {
    number <- sub(";$", "", substring(entity, 3))
    code <- if (grepl("^[xX]", number)) {
      suppressWarnings(strtoi(substring(number, 2), 16L))
    } else suppressWarnings(as.integer(number))
    valid <- !is.na(code) && code > 0L && code <= 0x10FFFF &&
      !(code >= 0xD800 && code <= 0xDFFF)
    value <- if (valid) intToUtf8(code) else " "
    hits <- stri_count_fixed(x, entity)
    record("HTML entities", hits > 0, sum(hits))
    x <- stri_replace_all_fixed(x, entity, value)
  }
  x
}

# Keep ZWJ and variation selectors until emoji graphemes have been extracted.
# Flag mojibake in the feature stage; do not guess arbitrary broken encodings.
fix_encoding <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  x <- iconv(enc2utf8(x), "UTF-8", "UTF-8", sub = " ")
  x[is.na(x)] <- ""
  # Remove trademark, registered and copyright symbols, and normalise apostrophes.
  x <- apply_rules(x, c("[\u2122\u00ae\u00a9]" = " ",
                        "[\u2018\u2019\u201b\u02bc\u00b4]" = "'"),
                   "Unicode punctuation")
  # Preserve the shrug emoticon's macron during compatibility normalization.
  x <- stri_replace_all_fixed(x, "\u00af", "<MACRON>")
  normalized <- stri_replace_all_fixed(stri_trans_nfkc(x), "<MACRON>", "\u00af")
  before_nfkc <- stri_replace_all_fixed(x, "<MACRON>", "\u00af")
  changed_nfkc <- before_nfkc != normalized
  record("Unicode compatibility normalisation", changed_nfkc, sum(changed_nfkc))
  x <- decode_entities(normalized)
  x <- apply_rules(x, c("&[A-Za-z][A-Za-z0-9]+;" = " "), "Unrecognised HTML entities")
  x <- apply_rules(x, c("[\u2122\u00ae\u00a9]" = " ",
    "[\u2018\u2019\u201b\u02bc\u00b4`]" = "'",
    "[\u201c\u201d\u201e\u00ab\u00bb]" = "\"",
    "[\u2010-\u2015\u2212]" = "-", "[\u200b\u2060\ufeff\u00ad]" = "",
    "[\u00a0\u2000-\u200a\u202f\u3000]" = " ",
    "[\\x00-\\x08\\x0B\\x0C\\x0E-\\x1F\\x7F]" = " "), "Punctuation and spaces")
  x
}

# Formatting and internet noise. Only real tags go: [the graphics] is kept.
remove_noise <- function(x) {
  x <- apply_rules(x, c("(?s)<!--.*?-->" = " ",
    "(?is)<(script|style)[^>]*>.*?</\\1>" = " ",
    "</?[a-zA-Z][^<>]*>" = " "), "HTML removal")
  x <- apply_rules(x, c("(?i)\\[/?(b|i|u|s|h[1-3]|url|spoiler|quote|code|noparse|list|olist|table|tr|th|td|img|strike|hr|\\*)(=[^\\]]*)?\\]" = " "),
    "BBCode removal")
  x <- apply_rules(x, c("(?i)\\b(https?://|www\\.)[^\\s\\[\\]]+" = " "), "URL removal")
  x <- apply_rules(x, c("[\\w.+-]+@[\\w-]+\\.[\\w.]+" = " "), "Email removal")
  x <- apply_rules(x, c("(?<![\\w@])@\\w{2,}" = " "), "Mention removal")
  # Steam review templates: an unticked box is NOT the reviewer's opinion
  x <- apply_rules(x, c("(?m)^[ \\t]*\u2610[^\\r\\n\u2611\u2612]*(?=[\u2611\u2612]|$)" = " "),
                   "Unticked template boxes")
  x <- apply_rules(x, c("[\u2611\u2612]" = " ", "(?m)^[ \\t]*[=\\-_~*#]{4,}[ \\t]*$" = " ",
    "[\u2500-\u259f\u2800-\u28ff]+" = " "), "Separators and ASCII art")
  x
}

light_clean <- function(x) squish(remove_noise(fix_encoding(x)))

#edgecase - camelCase
# Hashtags: split CamelCase (#PayToWin -> Pay To Win) before lowercasing
split_hashtags <- function(x) {
  tags <- unique(unlist(stri_extract_all_regex(x, "(?<![\\w#])#[A-Za-z]\\w*", omit_no_match = TRUE)))
  tags <- tags[order(-nchar(tags))]
  for (tag in tags) {
    words <- stri_replace_all_regex(substring(tag, 2), "(?<=[a-z])(?=[A-Z])", " ")
    record("Hashtags", stri_detect_fixed(x, tag), sum(stri_count_fixed(x, tag)))
    x <- stri_replace_all_fixed(x, tag, paste0(" ", words, " "))
  }
  x
}

# Split into grapheme clusters, not individual code points. A skin-tone
# modifier or a family ZWJ sequence is not counted as another emoji.
emoji_pattern <- "[\\p{Extended_Pictographic}\\p{Regional_Indicator}\\x{20E3}]"
is_emoji <- function(ch) {
  ch %in% names(emoji_labels) | stri_detect_regex(ch, emoji_pattern) %in% TRUE
}

# Extract emojis from a character vector, returning a list of character vectors.
get_emojis <- function(x) {
  lapply(stri_split_boundaries(x, type = "character"), function(ch) {
    ch[is_emoji(ch)]
  })
}

emoji_category <- function(emoji) {
  # Exact variants take precedence: plain heart and heart+VS16 may differ.
  if (emoji %in% names(emoji_labels)) return(unname(emoji_labels[emoji]))
  # A skin tone does not change the supplied meaning of a thumbs-up.
  base <- stri_replace_all_regex(emoji, "[\U0001F3FB-\U0001F3FF]", "")
  if (base %in% names(emoji_labels)) return(unname(emoji_labels[base]))
  base <- stri_replace_all_regex(base, "[\uFE0E\uFE0F]", "")
  if (base %in% names(emoji_labels)) return(unname(emoji_labels[base]))
  # Avoid inferring a category from only the first symbol in a ZWJ cluster.
  if (stri_length(base) != 1L) return("unknown")
  hit <- names(emoji_groups)[vapply(emoji_groups, function(g)
    stri_detect_fixed(g, base), logical(1))]
  if (length(hit)) hit[1] else "unknown"
}

# Map emojis to words in the cleaned text, emojis scored in dict folder
map_emojis <- function(x) {
  found <- get_emojis(x)
  record("Emoji processing", lengths(found) > 0, sum(lengths(found)), unlist(found))
  vapply(stri_split_boundaries(x, type = "character"), function(ch) {
    selected <- which(is_emoji(ch))
    if (length(selected)) {
      categories <- vapply(ch[selected], emoji_category, character(1))
      words <- unname(emoji_text[categories])
      ch[selected] <- ifelse(MAP_EMOJIS & !is.na(words),
                             paste0(" ", words, " "), " ")
    }
    paste(ch, collapse = "")
  }, character(1), USE.NAMES = FALSE)
}

# Use the same counting rules in the features and the report.
review_emojis <- function(x) {
  get_emojis(stri_replace_all_regex(x, "(?:\u2665(?![\uFE0E\uFE0F])){2,}|[\u2610-\u2612]", " "))
}

# Count the number of each emoji in the original text, and how many were retained 
#after cleaning. Return a data frame with columns for the emoji, its category, the initial count, the retained count, and the excluded count. 
#The data frame is sorted by initial count (descending) and then by emoji (ascending).

emoji_report <- function(text, keep) {
  found <- review_emojis(text)
  all_emoji <- unlist(found, use.names = FALSE)
  retained <- unlist(found[keep], use.names = FALSE)
  symbols <- unique(all_emoji)
  if (!length(symbols)) return(data.frame(emoji = character(), category = character(),
    initial_count = integer(), retained_count = integer(), excluded_count = integer()))
  out <- data.frame(emoji = symbols,
    category = vapply(symbols, emoji_category, character(1), USE.NAMES = FALSE),
    initial_count = tabulate(match(all_emoji, symbols), nbins = length(symbols)),
    retained_count = tabulate(match(retained, symbols), nbins = length(symbols)))
  out$excluded_count <- out$initial_count - out$retained_count
  out[order(-out$initial_count, out$emoji), , drop = FALSE]
}

# Try recognised single- and double-letter variants; leave known words intact.
elongation_replacement <- function(w, course = FALSE) {
  lower <- stri_trans_tolower(w)
  if (is_gaming(lower) || lower %in% c("aaa", "iii", "www", "xxx")) return(w)
  two <- stri_replace_all_regex(lower, "([a-z])\\1{2,}", "$1$1")
  one <- stri_replace_all_regex(lower, "([a-z])\\1{2,}", "$1")
  candidates <- unique(c(two, one))
  known <- candidates %in% known_words
  if (!any(known)) {
    known <- hunspell::hunspell_check(candidates, dict = english_dict)
  }
  # other exaggerations are left unchanged rather than invented.
  out <- if (any(known)) candidates[which(known)[1]] else if (course) two else lower
  if (identical(w, stri_trans_toupper(w))) stri_trans_toupper(out) else
    if (stri_detect_regex(w, "^[A-Z]")) paste0(stri_trans_toupper(substr(out, 1, 1)),
                                                 substring(out, 2)) else out
}

#
fix_elongation <- function(x, course = FALSE) {
  words <- unique(unlist(stri_extract_all_regex(
    x, "(?i)\\b[a-z]*([a-z])\\1{2,}[a-z]*\\b", omit_no_match = TRUE)))
  for (word in words) {
    replacement <- elongation_replacement(word, course)
    if (!identical(word, replacement))
      x <- apply_rules(x, whole_words(setNames(replacement, word)), "Repeated letters")
  }
  x
}

# Expanded and standardised text (sentence punctuation is still there)
normalise_text <- function(x) {
  x <- remove_noise(fix_encoding(x))
  # Steam masks swear words with hearts; handle this before emojis
  x <- apply_rules(x, c("(?:\u2665(?![\uFE0E\uFE0F])){2,}" = " censoredword "), "Steam-censored words")
  x <- split_hashtags(x)
  x <- apply_rules(x, emoticon_rules, "Emoticon processing")
  x <- map_emojis(x)
  x <- apply_rules(x, c("\\s*\\n+\\s*" = " . "), "Line breaks")
  lower <- stri_trans_tolower(x)
  record("Lowercase", x != lower, sum(stri_count_regex(x, "\\p{Lu}")))
  x <- lower
  x <- apply_rules(x, contraction_rules, "Contraction expansion")
  x <- apply_rules(x, profanity_rules, "Profanity normalisation")
  x <- apply_rules(x, slang_rules, "Slang normalisation")
  x <- fix_elongation(x)
  x <- apply_rules(x, spelling_rules, "Spelling correction")
  accented <- stri_count_regex(x, "(?=\\p{L})(?=\\p{Latin})[^a-z]")
  record("Accent transliteration", accented > 0, sum(accented))
  x <- stri_trans_general(x, "Latin-ASCII")          # cafe with accent -> cafe
  x <- apply_rules(x, hyphen_rules, "Hyphenated words")
  squish(x)
}

# Word list for the optional enhanced sentiment analysis.
dictionary_clean <- function(normalised) {
  x <- apply_rules(normalised, c("\\bcensoredword\\b" = " ", "[^\\x01-\\x7F]" = " "),
                   "Non-ASCII removal")
  x <- apply_rules(x, c("[0-9]+" = " "), "Number removal")
  x <- apply_rules(x, c("[^a-z' ]" = " "), "Punctuation and symbols")
  # Ambiguous 's/'d were not expanded. Drop the suffix without creating spurious
  # words such as "players" from "player's", or "hes" from "he's".
  x <- stri_replace_all_regex(x, "'(?:s|d)\\b", "")
  words <- stri_split_regex(squish(x), " ")
  words <- lapply(words, function(w) stri_replace_all_regex(w, "^'+|'+$", ""))
  kept <- lapply(words, function(w) w[nzchar(w) & (!w %in% stop_words | is_gaming(w))])
  removed <- lapply(words, function(w) w[nzchar(w) & w %in% stop_words & !is_gaming(w)])
  record("Stopword removal", lengths(removed) > 0, sum(lengths(removed)), unlist(removed))
  out <- vapply(kept, paste, character(1), collapse = " ", USE.NAMES = FALSE)
  squish(stri_replace_all_fixed(out, "'", ""))
}

# Clean a review by applying the dictionary cleaning function to the normalised text.
clean_review <- function(x) dictionary_clean(normalise_text(x))



# features(measured before information is destroyed) 

extract_features <- function(raw, text = NULL, expanded = NULL) {
  raw <- as.character(raw)
  if (!length(raw)) return(extract_features("")[FALSE, , drop = FALSE])
  raw[is.na(raw)] <- ""
  original <- raw
  raw <- fix_encoding(raw)
  if (is.null(text)) text <- light_clean(original)
  lower <- stri_trans_tolower(text)
  if (is.null(expanded)) expanded <- normalise_text(original)
  words <- stri_extract_all_words(text, omit_no_match = TRUE)
  n_words <- lengths(words)
  emojis <- review_emojis(text)
  categories <- lapply(emojis, function(e) vapply(e, emoji_category, character(1)))
  emoji_n <- function(group) vapply(categories, function(k) sum(k %in% group), numeric(1))
  emoticons <- function(p) Reduce(`+`, lapply(p, function(r) count(text, r)))

  # Ratings such as 10/10, 4/5, 80/100 or "4 out of 5" (not dates or 24/7)
  rating <- stri_match_first_regex(lower,
    "(?<![\\d/.+\\-])(\\d{1,3}(?:[.,]\\d+)?)\\s*(?:/|out of)\\s*(100|10|5)(?![\\d/]|[.,]\\d)")
  value <- as.numeric(str_replace(rating[, 2], ",", ".")); scale <- as.numeric(rating[, 3])
  invalid <- !is.na(value) & value > scale
  value[invalid] <- NA; scale[invalid] <- NA

  capitals <- count(text, "\\p{Lu}"); letters_n <- count(text, "\\p{L}")
  runs <- stri_extract_all_regex(text, "[!?]{2,}|\\.{2,}", omit_no_match = TRUE)

# the extract_features function takes raw text input and processes it to extract various features related to text structure,
# emojis, emoticons, emphasis, language, numbers, ratings, noise, and formatting. It returns a data frame containing these features for each input text.
  data.frame(
    # text structure
    char_length_raw = stri_length(original), word_count_raw = lengths(stri_extract_all_words(original, omit_no_match = TRUE)),
    word_count_light = n_words,
    sentence_count = ifelse(n_words == 0, 0, stri_count_boundaries(text, type = "sentence")),
    average_word_length = vapply(words, function(w) if (length(w)) mean(stri_length(w)) else 0, numeric(1)),
    unique_word_count = vapply(words, function(w) length(unique(tolower(w))), numeric(1)),
    # emojis and emoticons
    emoji_count = lengths(emojis), contains_emoji = lengths(emojis) > 0,
    emoji_positive_count = emoji_n(positive_emoji),
    emoji_negative_count = emoji_n(negative_emoji),
    emoji_anger_count = emoji_n("angry"), emoji_laughter_count = emoji_n("laugh"),
    emoji_sadness_count = emoji_n("sad"), emoji_unknown_count = emoji_n("unknown"),
    emoji_like_count = emoji_n("like"), emoji_disapprove_count = emoji_n("disapprove"),
    emoji_heartbreak_count = emoji_n("heart-break"), emoji_fire_count = emoji_n("fire"),
    emoji_right_count = emoji_n("right"), emoji_false_count = emoji_n("no/false"),
    emoji_hazard_count = emoji_n("hazard/stop"),
    positive_emoticon_count = emoticons(emoticon_positive),
    negative_emoticon_count = emoticons(emoticon_negative),
    neutral_emoticon_count = emoticons(emoticon_neutral),
    emoticon_count = emoticons(names(emoticon_rules)),
    # emphasis
    exclamation_count = count(text, "!"), question_mark_count = count(text, "\\?"),
    repeated_punct_count = lengths(runs), ellipsis_count = count(text, "\\.{3,}|\u2026"),
    max_punct_repetition = vapply(runs, function(r) max(0, stri_length(r)), numeric(1)),
    uppercase_char_count = capitals,
    uppercase_word_count = count(text, "\\b\\p{Lu}{2,}\\b"),
    uppercase_ratio = ifelse(letters_n > 0, capitals / letters_n, 0),
    elongated_word_count = count(lower, "\\b\\p{L}*(\\p{L})\\1{2,}\\p{L}*"),
    interrobang_count = count(text, "\\?!|!\\?"),
    contains_all_caps = count(text, "\\b\\p{Lu}{2,}\\b") > 0,
    contains_elongation = count(lower, "(\\p{L})\\1{2,}") > 0,
    max_letter_repetition = vapply(stri_extract_all_regex(lower, "(\\p{L})\\1+",
      omit_no_match = TRUE), function(r) max(0, stri_length(r)), numeric(1)),
    # language
    negation_count = count(expanded, negation_pattern),
    contains_negation = count(expanded, negation_pattern) > 0,
    contains_profanity = count(expanded, "\\b(fuck\\w*|shit\\w*|bullshit|ass|censoredword)\\b") > 0,
    intensifier_count = count(expanded, "\\b(very|really|extremely|absolutely|so|too)\\b"),
    contrast_word_count = count(expanded, "\\b(but|however|although|yet)\\b"),
    profanity_count = count(expanded, "\\b(fuck\\w*|shit\\w*|bullshit|ass|censoredword)\\b"),
    censored_word_count = count(raw, "(?:\u2665(?![\uFE0E\uFE0F])){2,}|\\w\\*+\\w|\\*{3,}"),
    contraction_count = count(lower, "\\b\\w+'(t|s|re|ve|ll|d|m)\\b"),
    gaming_slang_count = count(lower, "\\b(p2w|f2p|qol|rng|gg|op|dps|npc|afk|mtx|dlc|poe2?|arpg|noob|nerf\\w*|buff\\w*|grind\\w*|lag\\w*)\\b"),
    key_phrases = vapply(expanded, function(t) paste(phrases[stri_detect_fixed(t, phrases)], collapse = "; "), character(1), USE.NAMES = FALSE),
    # numbers and ratings
    rating_value = value, rating_scale = scale, rating_normalized = value / scale,
    contains_rating = !is.na(value), numeric_token_count = count(lower, "\\b\\d+(\\.\\d+)?\\b"),
    # noise and formatting
    url_count = count(raw, "(?i)\\b(https?://|www\\.)"),
    html_tag_count = count(raw, "</?[a-zA-Z][^<>]*>"),
    bbcode_count = count(raw, "(?i)\\[/?(b|i|u|h[1-3]|url|spoiler|quote|code|list|table|tr|th|td|img|strike|\\*)(=[^\\]]*)?\\]"),
    hashtag_count = count(raw, "(?<!\\w)#[A-Za-z]\\w+"),
    mention_count = count(raw, "(?<![\\w@])@\\w{2,}"),
    non_ascii_count = count(original, "[^\\x00-\\x7F]"),
    
    # broken characters left by a wrong encoding
    encoding_flag = stri_detect_regex(original, "\u00e2\u20ac|\u00c3[\u0080-\u00bf]|\ufffd"),
    ascii_art_flag = stri_length(raw) > 100 &
      count(raw, "[^\\p{L}\\p{N}\\s]") / pmax(stri_length(raw), 1) > 0.4,
    spam_flag = stri_detect_regex(lower, "referral code|promo code|use my code|buy cheap|cheap currency") |
      (n_words > 20 & vapply(words, function(w) length(unique(tolower(w))), numeric(1)) < 0.2 * n_words) |
      stri_detect_regex(lower, "\\b[bcdfghjklmnpqrstvwxz]{8,}\\b"),
    url_only_flag = count(raw, "(?i)https?://|www\\.") > 0 & n_words == 0,
    punctuation_only_flag = nzchar(squish(raw)) & stri_detect_regex(raw, "^[\\p{P}\\s]+$"),
    language_flag = count(text, "[\\p{L}&&[^\\p{Latin}]]") > 0.3 * pmax(letters_n, 1)
  )
}


# dataset helpers (cleaning?)
# These helpers accept both the dotted names from nested JSON and the underscore
# names used by the earlier data-collection script. Original columns stay intact.

get_column <- function(d, candidates, default = NA_real_) {
  found <- intersect(candidates, names(d))
  if (length(found)) d[[found[1]]] else rep(default, nrow(d))
}

numeric_column <- function(x) suppressWarnings(as.numeric(as.character(x)))

utc_timestamp <- function(x) {
  if (inherits(x, "POSIXt")) return(as.POSIXct(x, tz = "UTC"))
  if (inherits(x, "Date")) return(as.POSIXct(x, tz = "UTC"))
  # The Steam endpoint returns Unix seconds; accept ISO dates exported as text.
  if (is.numeric(x)) return(as.POSIXct(x, origin = "1970-01-01", tz = "UTC"))
  x <- as.character(x)
  out <- rep(as.POSIXct(NA, tz = "UTC"), length(x))
  numeric_text <- !is.na(x) & grepl("^[0-9]+(?:\\.[0-9]+)?$", x, perl = TRUE)
  out[numeric_text] <- as.POSIXct(as.numeric(x[numeric_text]),
                                  origin = "1970-01-01", tz = "UTC")
  for (fmt in c("%Y-%m-%dT%H:%M:%OSZ", "%Y-%m-%d %H:%M:%OS", "%Y-%m-%d")) {
    todo <- which(is.na(out) & !is.na(x))
    if (length(todo))
      out[todo] <- suppressWarnings(as.POSIXct(x[todo], format = fmt, tz = "UTC"))
  }
  out
}

# Choose one usable record per nonmissing ID. Prefer valid course text, then
# the latest update, then the longer review. Missing IDs are flagged but not
# collapsed into one duplicate. Original row number provides a stable key.
duplicate_flags <- function(id, course_ok, updated, raw_text) {
  missing <- is.na(id) | !nzchar(trimws(id))
  duplicate <- rep(FALSE, length(id))
  valid <- which(!missing)
  if (length(valid)) {
    text_length <- stri_length(raw_text)
    text_length[is.na(text_length)] <- 0L
    timestamp <- as.numeric(updated)
    timestamp[is.na(timestamp)] <- -Inf
    order_valid <- valid[order(-as.integer(course_ok[valid]), -timestamp[valid],
                               -text_length[valid], valid)]
    duplicate[order_valid] <- duplicated(id[order_valid])
  }
  list(missing = missing, duplicate = duplicate)
}

audit_table <- function(n) {
  if (!length(audit$rows))
    return(data.frame(operation = character(), reviews_affected = integer(),
                      items_changed = numeric(), percent_affected = numeric()))
  out <- data.frame(operation = names(audit$rows),
                    reviews_affected = vapply(audit$rows, sum, numeric(1)),
                    items_changed = unlist(audit$items, use.names = FALSE),
                    row.names = NULL)
  out$percent_affected <- if (n) round(100 * out$reviews_affected / n, 2) else 0
  out
}

# One spell-check audit, not three separate datasets. Retain the original case
# to show why the spell checker can treat e.g. American/american differently.
spell_report <- function(spelled) {
  words <- unique(c(spelled$unknown, spelled$protected, spelled$removed))
  if (!length(words)) return(data.frame(word = character(), hunspell_rejected = integer(),
    gaming_rescued = integer(), actually_removed = integer()))
  freq <- function(x) tabulate(match(x, words), nbins = length(words))
  out <- data.frame(word = words, hunspell_rejected = freq(spelled$unknown),
                    gaming_rescued = freq(spelled$protected),
                    actually_removed = freq(spelled$removed))
  out[order(-out$hunspell_rejected, out$word), , drop = FALSE]
}

prepare_reviews <- function(gamereviews, protect_gaming = PROTECT_GAMING_TERMS) {
  if (!is.data.frame(gamereviews)) stop("gamereviews must be a data.frame.")
  if (!all(c("recommendationid", "review") %in% names(gamereviews)))
    stop("Missing required columns: recommendationid and/or review.")
  if (!nrow(gamereviews)) stop("No review rows were collected. Run data collection first.")
  if (anyDuplicated(names(gamereviews))) stop("Input has duplicated column names.")

  data <- gamereviews
  n <- nrow(data)
  id <- trimws(as.character(data$recommendationid))
  raw <- as.character(data$review)
  blank <- is.na(raw) | !nzchar(stri_trim_both(raw), keepNA = TRUE)
  blank[is.na(blank)] <- TRUE
  created <- utc_timestamp(get_column(data, "timestamp_created"))
  updated <- utc_timestamp(get_column(data, "timestamp_updated"))
  playtime <- numeric_column(get_column(data, c("author_playtime_forever",
                                                "author.playtime_forever")))
  at_review <- numeric_column(get_column(data, c("author_playtime_at_review",
                                                 "author.playtime_at_review")))
  votes_up <- numeric_column(get_column(data, "votes_up"))
  votes_funny <- numeric_column(get_column(data, "votes_funny"))
  weighted <- numeric_column(get_column(data, "weighted_vote_score"))

  # Preserve original metadata and review column. Record a stable row key for
  # all records, even if a recommendation ID is absent.
  data$source_row <- seq_len(n)
  data$rating <- extract_rating(raw)
  data$missing_review_flag <- blank
  data$duplicate_row_flag <- duplicated(gamereviews)
  data$duplicate_text_flag <- !blank & (duplicated(raw) | duplicated(raw, fromLast = TRUE))
  data$copypasta_flag <- data$duplicate_text_flag & stri_length(raw) >= 100
  data$copypasta_flag[is.na(data$copypasta_flag)] <- FALSE
  data$invalid_timestamp_flag <- is.na(created) |
    created < as.POSIXct("2013-01-01", tz = "UTC") | created > Sys.time() |
    (!is.na(updated) & updated < created)
  data$invalid_playtime_flag <- (!is.na(playtime) & playtime < 0) |
    (!is.na(at_review) & at_review < 0) |
    (!is.na(playtime) & !is.na(at_review) & at_review > playtime)
  data$invalid_votes_flag <- (!is.na(votes_up) & votes_up < 0) |
    (!is.na(votes_funny) & votes_funny < 0) |
    (!is.na(weighted) & (weighted < 0 | weighted > 1))

  # Required pipeline: regex cleaning, case-sensitive spell check, lowercase,
  # stopword removal (except not). No stemming or lemmatization.
  reset_audit()
  course <- course_regex_clean(raw)
  spelled <- course_spell_check(course$text, protect_gaming)
  after_lower <- stri_trans_tolower(spelled$text)
  data$review_clean <- finish_course(spelled$text)

  # Two useful text columns in the same data.frame, not two extra datasets.
  data$review_api <- light_clean(raw)
  reset_audit(n)
  normalised <- normalise_text(raw)
  data$review_sentiment <- dictionary_clean(normalised)
  enhanced_audit <- audit_table(n)
  reset_audit()
  features <- extract_features(raw, data$review_api, normalised)

  collisions <- intersect(names(data), names(features))
  if (length(collisions)) stop("Input already has feature columns: ", paste(collisions, collapse = ", "))
  data <- cbind(data, features)
  data$n_tokens <- stri_count_regex(data$review_clean, "\\S+")
  data$word_count_clean <- data$n_tokens
  data$word_count_sentiment <- stri_count_regex(data$review_sentiment, "\\S+")
  data$lexical_diversity <- ifelse(data$word_count_light > 0,
                                  data$unique_word_count / data$word_count_light, 0)
  # Preserve original metadata fields. Flag impossible quantities; do not impute.
  data$playtime_total_hr <- ifelse(is.na(playtime) | playtime < 0, NA_real_, playtime / 60)
  data$playtime_rev_hr <- ifelse(is.na(at_review) | at_review < 0, NA_real_, at_review / 60)
  for (pair in list(c("author_playtime_forever", "author.playtime_forever"),
                    c("author_playtime_at_review", "author.playtime_at_review"))) {
    hit <- intersect(pair, names(data))
    if (length(hit) == 1) data[[setdiff(pair, hit)]] <- data[[hit]]
  }

  # All sentiment methods work on the same resulting rows.
  # Exclude only blank/empty dictionary text and duplicate IDs. Other problems
  # are flagged for investigation, not automatically treated as spam.
  course_ok <- nzchar(data$review_clean)
  dup <- duplicate_flags(id, course_ok, updated, raw)
  data$missing_id_flag <- dup$missing
  data$duplicate_id_flag <- dup$duplicate
  reason <- ifelse(dup$duplicate, "duplicate ID",
                   ifelse(blank, "missing text", ifelse(!course_ok, "empty after cleaning", "")))
  keep <- reason == ""
  emoji_inventory <- emoji_report(data$review_api, keep)
  # In the unusual case that light cleaning removes everything but course
  # cleaning retains text, use original text so the same row can be sent to API.
  repair_api <- keep & !nzchar(data$review_api)
  data$review_api[repair_api] <- raw[repair_api]
  data$api_raw_fallback_flag <- repair_api

  first <- c("source_row", "recommendationid", "review", "review_clean",
             "review_api", "review_sentiment", "rating")
  data <- data[c(first, setdiff(names(data), first))]
  final <- data[keep, , drop = FALSE]
  rownames(final) <- NULL

  causes <- c("duplicate ID", "missing text", "empty after cleaning")
  attrition <- data.frame(step = c("collected", causes, "final sample"),
    n = c(n, vapply(causes, function(r) sum(reason == r), integer(1)), nrow(final)))
  attrition$percent_initial <- round(100 * attrition$n / n, 2)
  flag_cols <- grep("_flag$", names(data), value = TRUE)
  quality <- data.frame(check = c(paste("missing:", names(gamereviews)), flag_cols),
    n = c(colSums(is.na(gamereviews)), colSums(data[flag_cols], na.rm = TRUE)),
    input_class = c(vapply(gamereviews, function(x) paste(class(x), collapse = "; "),
                           character(1)), rep(NA_character_, length(flag_cols))),
    row.names = NULL)
  # Report excluded IDs and row keys; original text remains available in raw RData.
  exclusions <- data.frame(source_row = data$source_row, review_id = id, reason = reason,
                           emoji_count = data$emoji_count, rating = data$rating,
                           non_ascii_count = data$non_ascii_count, stringsAsFactors = FALSE)
  exclusions <- exclusions[!keep, , drop = FALSE]

  # The dictionary and enhanced text counts use all initial reviews, not just survivors.
  course_audit <- data.frame(pipeline = "review_clean",
    operation = c("extract rating (nonmissing)", names(course$changed),
                  "spell filter", "lowercase", "stopwords, except not / final single character"),
    reviews_affected = c(sum(!is.na(data$rating)), unname(course$changed),
                         sum(spelled$text != course$text), sum(after_lower != spelled$text),
                         sum(data$review_clean != after_lower)),
    items_changed = NA_real_)
  course_audit$percent_affected <- round(100 * course_audit$reviews_affected / n, 2)
  enhanced_audit$pipeline <- rep("review_sentiment", nrow(enhanced_audit))
  transformations <- rbind(course_audit, enhanced_audit[names(course_audit)])

  # Quantify text loss on identical input rows at each stage. The audit is a
  # small summary table, not a second review dataset.
  measure <- function(stage, x) {
    w <- unlist(stri_extract_all_words(stri_trans_tolower(x), omit_no_match = TRUE),
                use.names = FALSE)
    data.frame(stage = stage, characters = sum(stri_length(x), na.rm = TRUE),
      tokens = length(w), vocabulary = length(unique(w)))
  }
  loss <- do.call(rbind, lapply(c("review", "review_clean", "review_api",
                                  "review_sentiment"), function(k) measure(k, data[[k]])))
  checked_words <- spell_report(spelled)
  nonmissing_ids <- trimws(as.character(final$recommendationid))
  nonmissing_ids <- nonmissing_ids[!is.na(nonmissing_ids) & nzchar(nonmissing_ids)]
  final_tokens <- unlist(stri_split_regex(final$review_clean, " "), use.names = FALSE)

  # Verify the same rows can feed all analyses and that no required
  # stopwords except 'not' survived. 
  stopifnot(nrow(data) == n, identical(data$review, gamereviews$review),
            identical(final$review, gamereviews$review[keep]),
            !anyNA(data$review_clean), all(nzchar(final$review_clean)),
            !anyNA(final$review_api), all(nzchar(final$review_api)),
            !anyDuplicated(nonmissing_ids), !any(final_tokens %in% course_stopwords),
            !any(stri_detect_regex(final$review_clean, "[^a-z ]")),
            nrow(final) + nrow(exclusions) == n, sum(attrition$n[-1]) == n,
            sum(emoji_inventory$initial_count) == sum(data$emoji_count),
            sum(emoji_inventory$retained_count) == sum(final$emoji_count),
            all(transformations$reviews_affected <= n))
  if (!nrow(final)) stop("No usable course reviews remain after cleaning. Inspect the input.")
  list(final = final, attrition = attrition, quality = quality,
       transformations = transformations, spellcheck = checked_words,
       exclusions = exclusions, loss = loss, emojis = emoji_inventory)
}

#run ~save

run_cleaning <- function(root = project_root()) {
  raw_file <- file.path(root, "01_data/raw/gamereviews.RData")
  if (!file.exists(raw_file)) stop("Raw reviews not found: ", raw_file)
  input <- new.env(parent = emptyenv())
  load(raw_file, envir = input)
  object <- if (exists("gamereviews", input, inherits = FALSE)) "gamereviews" else
    if (exists("game.rev", input, inherits = FALSE)) "game.rev" else
      stop("RData does not contain gamereviews or game.rev.")
  gamereviews <- get(object, envir = input, inherits = FALSE)
  cat("\nInput: ", nrow(gamereviews), " rows, ", ncol(gamereviews), " columns\n", sep = "")
  print(names(gamereviews))
  print(vapply(gamereviews, function(x) paste(class(x), collapse = "; "), character(1)))
  print(colSums(is.na(gamereviews)))

  result <- prepare_reviews(gamereviews)
  reviews_final <- result$final
  attrition <- result$attrition


  processed_dir <- file.path(root, "01_data", "processed")
  dir.create(processed_dir, recursive = TRUE, showWarnings = FALSE)
  rdata_file <- file.path(processed_dir, "reviews_final.RData")
  csv_file <- file.path(processed_dir, "reviews_final.csv")
  save(reviews_final, attrition, file = rdata_file)
  write.csv(reviews_final, csv_file, row.names = FALSE, fileEncoding = "UTF-8")

  # if the report directory does not exist, check for an older "report" directory and use that instead.
  report_dir <- file.path(root, "03_report")
  if (!dir.exists(report_dir) && dir.exists(file.path(root, "report")))
    report_dir <- file.path(root, "report")
  dir.create(report_dir, recursive = TRUE, showWarnings = FALSE)
  report_file <- file.path(report_dir, "reports.txt")


  old_options <- options(width = 160, max.print = .Machine$integer.max)
  on.exit(options(old_options), add = TRUE)
  show <- function(title, x) c("", title,
    if (nrow(x)) capture.output(print(x, row.names = FALSE)) else "(none)")
  report_lines <- c("DATA CLEANING REPORT - Path of Exile reviews",
    paste("Protect verified gaming vocabulary:", PROTECT_GAMING_TERMS),
    paste("Word lists:", dictionary_file),
    paste("Emoji definitions:", if (is.na(emoji_file)) "dictionary_words.R (fallback)" else emoji_file),
    "Original review is preserved. review_clean is for word dictionaries.",
    "review_api is lightly cleaned for RoBERTa; review_sentiment is optional enhanced text.",
    "All three text columns use the same retained review rows.",
    "Language flags are non-Latin-script heuristics, not language detection.",
    "Spam flags are screening indicators, not verified spam.",
    "Emoji labels and ratings are heuristics, not sentiment ground truth.",
    "Emoji counts below use light text before and after row exclusion.",
    "Repeated plain black hearts are treated as possible Steam censorship; template boxes are not emojis.",
    "Unknown symbols remain unclassified. Other labels such as fire, right and no/false are not polarity labels.",
    "The reference CSV frequencies are not reused as observed counts.",
    show("A. Observation attrition", attrition),
    show("B. Cleaning transformations (review_clean and review_sentiment)", result$transformations),
    show("C. Spell-check rejections (complete)", result$spellcheck),
    show("D. Data-quality checks (including zero counts)", result$quality),
    show("E. Information loss (same initial rows)", result$loss),
    show("F. Excluded observations", result$exclusions),
    show("G. Emoji inventory and categories", result$emojis),
    "", "H. R session details", capture.output(sessionInfo()))
  writeLines(enc2utf8(report_lines), report_file, useBytes = TRUE)

  print(attrition, row.names = FALSE)
  cat("\nFirst cleaned reviews:\n")
  for (i in seq_len(min(3L, nrow(reviews_final)))) {
    cat("\nRAW: ", substr(reviews_final$review[i], 1, 150),
        "\nDICTIONARY: ", substr(reviews_final$review_clean[i], 1, 150),
        "\nAPI: ", substr(reviews_final$review_api[i], 1, 150), "\n", sep = "")
  }
  cat("\nSaved:\n", rdata_file, "\n", csv_file, "\n", report_file, "\n", sep = "")
  invisible(result)
}

if (RUN_PIPELINE) run_cleaning()
