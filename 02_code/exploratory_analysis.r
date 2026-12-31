# Task 4 - descriptive analysis of Path of Exile and its Steam reviews
# The Inputs: top100.RData, gamesummary.RData, gamereviews.RData, reviews_final.RData
# Outputs: 03_report/reports.txt (EDA section) and 03_report/graphs/task4_*.png
# <only read data from the saved RData files

#among questions to consider: How many reviews were collected, and how many were retained after cleaning?
# What share of the retained reviews are positive versus negative?
# How do the raw and retained samples compare to the Steam total? 
#Are there any missing or inconsistent metadata fields? 
#How many reviews contain emojis, and which emoji categories are most common?

#my exploratory analysis would address at least:
#1. What is Path of Exile, and how popular is it?
#2. What reviews did we collect, and how did cleaning affect the sample?
#3. What are the characteristics of the players who wrote these reviews?
#4. What do the reviews contain?
#5. How do recommended and non-recommended reviews differ?

packages <- c("ggplot2", "stringi") #ggplot2 for plotting, stringi for text processing
missing_packages <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)] #the packages that are not installed
if (length(missing_packages)) #if any packages are missing, stop and tell the user to install them
  stop("Install missing packages with install.packages(c(",
       paste(sprintf('"%s"', missing_packages), collapse = ", "), "))")
library(ggplot2) 

eda_project_root <- function() { #to find the project root folder containing 01_data and 02_code, even if the current working directory is a subfolder
  candidates <- c(".", "..", "../..")
  ok <- dir.exists(file.path(candidates, "01_data")) &
        dir.exists(file.path(candidates, "02_code"))
  if (!any(ok)) stop("Open the R project folder containing 01_data and 02_code.")
  normalizePath(candidates[which(ok)[1]], mustWork = TRUE)
}

# Find the first existing file among a list of candidates
first_file <- function(root, candidates, required = TRUE) {
  paths <- file.path(root, candidates)
  hit <- paths[file.exists(paths) & !dir.exists(paths)]
  if (length(hit)) return(hit[1])
  if (required) stop("File not found. Checked:\n", paste(paths, collapse = "\n"),
                     call. = FALSE)
  NA_character_
}

# Read an RData file and return the specified objects
read_rdata <- function(path, object_names) {
  env <- new.env(parent = emptyenv())
  loaded <- load(path, envir = env)
  hit <- intersect(object_names, loaded) #find the first object that matches the expected names
  if (!length(hit)) #if none of the expected objects were found, stop with an error message
    stop("Expected ", paste(object_names, collapse = " or "), " in ", path,
         "; found: ", paste(loaded, collapse = ", "))
  list(data = get(hit[1], envir = env, inherits = FALSE), env = env) #return the data and the environment containing all loaded objects
}

# Steam field names in older scripts may use dots instead of underscores.
key <- function(x) gsub("[^a-z0-9]", "", tolower(x))
find_col <- function(d, candidates) {
  hit <- match(key(candidates), key(names(d))) #find the first candidate that matches a column name in d, ignoring case and punctuation
  hit <- hit[!is.na(hit)] 
  if (length(hit)) names(d)[hit[1]] else NA_character_ #return the name of the first matching column, or NA if none found
}
# the functions are used to extract and clean columns from the data frames, handling missing values and converting to numeric where appropriate.
col_or_na <- function(d, candidates) {
  nm <- find_col(d, candidates)
  if (is.na(nm)) rep(NA, nrow(d)) else d[[nm]]
}
# to convert a column to numeric, handling commas and whitespace, and replacing non-finite values with NA.
num <- function(x) {
  v <- if (is.numeric(x)) as.numeric(x) else
    suppressWarnings(as.numeric(gsub(",", "", trimws(as.character(x)), fixed = TRUE)))
  v[!is.finite(v)] <- NA_real_
  v
}
# to convert a column to a non-negative numeric value, handling commas and whitespace, and replacing negative values with NA.
nonneg <- function(x) {
  x <- num(x)
  x[!is.na(x) & x < 0] <- NA_real_
  x
}

# Steam times are either saved POSIXct dates or Unix timestamps (seconds).
# Use creation time, and report dates in UTC.
utc_date <- function(x) {
  if (inherits(x, "Date")) return(x)
  if (inherits(x, "POSIXt")) return(as.Date(x, tz = "UTC"))
  z <- as.character(x)
  stamp <- rep(as.POSIXct(NA_character_, tz = "UTC"), length(z))
  epoch <- !is.na(z) & grepl("^[0-9]+(\\.[0-9]+)?$", z)
  if (any(epoch)) stamp[epoch] <- as.POSIXct(num(z[epoch]), origin = "1970-01-01", tz = "UTC")
  for (fmt in c("%Y-%m-%d %H:%M:%OS", "%Y-%m-%dT%H:%M:%OS", "%Y-%m-%d")) {
    todo <- is.na(stamp) & !is.na(z)
    if (any(todo)) stamp[todo] <- suppressWarnings(as.POSIXct(z[todo], format = fmt, tz = "UTC"))
  }
  as.Date(stamp, tz = "UTC")
}

# the recommendation function converts various representations of recommendations into a standardized factor with levels "Recommended", "Not recommended", and "Unknown". It handles different cases and formats, ensuring consistent labeling for analysis.
rec_levels <- c("Recommended", "Not recommended", "Unknown")
#to standardize the recommendation labels, converting various representations of recommendations into a consistent factor with levels "Recommended", "Not recommended", and "Unknown".
recommendation <- function(x) {
  x <- tolower(trimws(as.character(x)))
  out <- rep("Unknown", length(x))
  out[x %in% c("true", "1", "yes", "t")] <- "Recommended"
  out[x %in% c("false", "0", "no", "f")] <- "Not recommended"
  factor(out, levels = rec_levels)
}

# Utility functions for formatting counts and percentages for display in tables and plots. The pct function calculates percentages while handling division by zero and non-finite values. 
#The count_label function formats numeric counts with commas, and the percent_label function formats percentages with two decimal places.
pct <- function(n, denominator) {
  out <- 100 * n / denominator
  out[!is.finite(out) | rep_len(denominator, length(out)) <= 0] <- NA_real_
  out
}
count_label <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
percent_label <- function(x) ifelse(is.na(x), "NA", sprintf("%.2f%%", x))

#  Descriptive statistics 
# the numeric_summary function computes summary statistics for a numeric vector, including count, missing values, mean, standard deviation, min, quartiles, and max. 
#It returns a data frame with these statistics along with the sample label and variable name.
numeric_summary <- function(x, label, sample) {
  x <- num(x)
  v <- x[!is.na(x)]
  n <- length(v)
  q <- if (n) as.numeric(quantile(v, c(.25, .50, .75), names = FALSE)) else rep(NA_real_, 3)
  data.frame(sample = sample, variable = label, n = n, missing_or_invalid = length(x) - n,
    mean = if (n) mean(v) else NA_real_, sd = if (n > 1) sd(v) else NA_real_,
    min = if (n) min(v) else NA_real_, q1 = q[1], median = q[2], q3 = q[3],
    max = if (n) max(v) else NA_real_, stringsAsFactors = FALSE)
}

# text_metrics function computes the number of characters and words in a given text vector.
#  uses the stringi package to calculate the length of each string and extract words, returning a list with character and word counts.
text_metrics <- function(text) {
  x <- as.character(text)
  chars <- stringi::stri_length(x)
  words <- lengths(stringi::stri_extract_all_words(x, omit_no_match = TRUE))
  words[is.na(x)] <- NA_integer_
  list(chars = chars, words = words)
}

#review_metrics function extracts relevant metrics from a data frame of reviews, including recommendation status, creation date, playtime, character and word counts, votes, and author statistics.
review_metrics <- function(d, sample) {
  raw <- as.character(col_or_na(d, c("review", "review_raw")))
  words <- text_metrics(raw)
  total_minutes <- col_or_na(d, c("author_playtime_forever", "author.playtime_forever"))
  review_minutes <- col_or_na(d, c("author_playtime_at_review", "author.playtime_at_review"))
  # The Steam API stores minutes. Reuse saved hour columns only if minute
  # columns are absent (never divide an already-converted column by 60 again).
  total <- if (!is.na(find_col(d, "author_playtime_forever"))) nonneg(total_minutes) / 60 else
             nonneg(col_or_na(d, "playtime_total_hr"))
  at_review <- if (!is.na(find_col(d, "author_playtime_at_review"))) nonneg(review_minutes) / 60 else
                 nonneg(col_or_na(d, "playtime_rev_hr"))
  inconsistent <- !is.na(total) & !is.na(at_review) & at_review > total
  # Suppress impossible pairs only in playtime analyses, not from the sample.
  total[inconsistent] <- NA_real_
  at_review[inconsistent] <- NA_real_

  created <- utc_date(col_or_na(d, "timestamp_created"))
  bad_date <- !is.na(created) & (created < as.Date("2003-01-01") | created > Sys.Date())
  created[bad_date] <- as.Date(NA_character_)

  data.frame(sample = rep(sample, nrow(d)), recommendation = recommendation(col_or_na(d, "voted_up")),
    date = created, playtime_total_h = total, playtime_at_review_h = at_review,
    inconsistent_playtime = inconsistent, invalid_creation_date = bad_date,
    original_characters = words$chars, original_words = words$words,
    helpful_votes = nonneg(col_or_na(d, "votes_up")),
    funny_votes = nonneg(col_or_na(d, "votes_funny")),
    author_reviews = nonneg(col_or_na(d, "author_num_reviews")),
    author_games_owned = nonneg(col_or_na(d, "author_num_games_owned")),
    last_two_weeks_h = nonneg(col_or_na(d, "author_playtime_last_two_weeks")) / 60,
    stringsAsFactors = FALSE)
}

recommendation_table <- function(x, sample) {
  n <- as.integer(table(factor(x, levels = rec_levels)))
  data.frame(sample = sample, recommendation = rec_levels, n = n,
    percentage = pct(n, sum(n)), stringsAsFactors = FALSE)
}

# Check that the retained data come from the same raw collection.
# source_row is the stable key added by the current cleaning script.
check_alignment <- function(raw, final) {
  if (nrow(final) > nrow(raw)) stop("Retained sample is larger than raw data.")
  if ("source_row" %in% names(final)) {
    idx <- num(final$source_row)
    if (anyNA(idx) || any(idx != floor(idx) | idx < 1 | idx > nrow(raw)) || anyDuplicated(idx))
      stop("Invalid source_row in reviews_final. Check that the raw and cleaned files match.")
    if (!identical(as.character(raw$recommendationid[idx]), as.character(final$recommendationid)) ||
        !identical(as.character(raw$review[idx]), as.character(final$review)))
      stop("Raw and retained review IDs/text do not match. Use files from the same cleaning run.")
    return("Verified using source_row, recommendation IDs and original review text.")
  }
  raw_id <- as.character(raw$recommendationid)
  final_id <- as.character(final$recommendationid)
  if (all(!is.na(final_id) & nzchar(final_id)) &&
      !anyDuplicated(raw_id) && !anyDuplicated(final_id)) {
    idx <- match(final_id, raw_id)
    if (anyNA(idx) || !identical(as.character(raw$review[idx]), as.character(final$review)))
      stop("Raw and cleaned files appear to be from different collections.")
    return("Verified by unique recommendation IDs and original review text.")
  }
  "Unable to verify row-by-row alignment: source_row unavailable and IDs not uniquely usable."
}

# Attrition is taken from the saved cleaning audit; do not guess why rows disappeared.
attrition_table <- function(raw_n, final_n, env) {
  if (exists("attrition", envir = env, inherits = FALSE)) {
    a <- get("attrition", envir = env, inherits = FALSE)
    expected <- c("collected", "duplicate ID", "missing text", "empty after cleaning", "final sample")
    if (is.data.frame(a) && all(c("step", "n") %in% names(a))) {
      idx <- match(tolower(expected), tolower(trimws(as.character(a$step))))
      if (!anyNA(idx)) {
        counts <- num(a$n[idx])
        if (all(is.finite(counts)) && all(counts >= 0 & counts == floor(counts)) &&
            counts[1] == raw_n && counts[5] == final_n &&
            sum(counts[2:4]) + final_n == raw_n)
          return(data.frame(step = c("Collected", "Duplicate IDs", "Missing / blank text",
                                     "Empty after cleaning", "Retained"),
                            n = counts, percentage_initial = pct(counts, raw_n)))
      }
    }
  }
  data.frame(step = c("Collected", "Excluded (reason unavailable)", "Retained"),
    n = c(raw_n, raw_n - final_n, final_n),
    percentage_initial = pct(c(raw_n, raw_n - final_n, final_n), raw_n))
}

missing_table <- function(d) {
  data.frame(variable = names(d), missing = vapply(d, function(x) sum(is.na(x)), numeric(1)),
             stringsAsFactors = FALSE)
}

# Follow the team's emoji definitions. The Freq column in the CSV is NOT used
# as an observed count; frequencies below are measured from retained review_api.
emoji_inventory <- function(final, root) {
  labels <- setNames(character(), character())
  groups <- list()
  notes <- character()
  dict <- first_file(root, c("02_code/dictionaries.R/dictionary_words.R",
    "02_code/dictionaries_R/dictionary_words.R", "02_code/R/dictionaries_R/dictionary_words.R",
    "02_code/dictionaries.R/dictionary_words", "02_code/dictionaries_R/dictionary_words",
    "02_code/dictionaries_R/dictionary_words.r"), required = FALSE)
  if (!is.na(dict)) {
    e <- new.env(parent = globalenv())
    e$KEEP_EXTRA_WORDS <- TRUE
    tryCatch({
      source(dict, local = e, encoding = "UTF-8")
      if (exists("emoji_labels", e, inherits = FALSE)) labels <- e$emoji_labels
      if (exists("emoji_groups", e, inherits = FALSE)) groups <- e$emoji_groups
    }, error = function(err) {
      notes <<- c(notes, paste("Dictionary definitions could not be loaded:", conditionMessage(err)))
    })
  }
  csv <- first_file(root, c("01_data/dictionaries/emoji.csv", "01_data/dictionaries/emoji_categories.csv",
    "02_code/dictionaries_R/emoji.csv", "02_code/dictionaries_R/emoji_categories.csv",
    "02_code/dictionaries.R/emoji.csv", "02_code/dictionaries.R/emoji_categories.csv",
    "dictionaries/emoji.csv", "dictionaries/emoji_categories.csv"), required = FALSE)
  if (!is.na(csv)) {
    lookup <- tryCatch(read.csv(csv, fileEncoding = "UTF-8", stringsAsFactors = FALSE,
                               colClasses = "character", check.names = FALSE),
                       error = function(err) NULL)
    if (!is.null(lookup)) {
      names(lookup) <- tolower(trimws(sub("^\ufeff", "", names(lookup))))
      if (all(c("emoji", "category") %in% names(lookup))) {
        good <- !is.na(lookup$emoji) & nzchar(lookup$emoji) &
                !is.na(lookup$category) & nzchar(trimws(lookup$category))
        lookup <- lookup[good, , drop = FALSE]
        # Match the cleaning script's category spelling.
        lookup$category <- tolower(trimws(lookup$category))
        lookup$category[lookup$category %in% c("no, flase", "no, false")] <- "no/false"
        lookup <- lookup[!duplicated(lookup$emoji), , drop = FALSE]
        labels[lookup$emoji] <- lookup$category
      } else notes <- c(notes, "Emoji CSV lacks emoji/category columns.")
    } else notes <- c(notes, "Emoji CSV could not be read.")
  }
  labels <- labels[!is.na(labels) & nzchar(labels)]
  if (!length(labels)) notes <- c(notes, "No emoji lookup available: unrecognized symbols are classified as unknown.")

  category <- function(symbol) {
    if (symbol %in% names(labels)) return(unname(labels[symbol]))
    base <- stringi::stri_replace_all_regex(symbol, "[\U0001F3FB-\U0001F3FF]", "")
    if (base %in% names(labels)) return(unname(labels[base]))
    base <- stringi::stri_replace_all_regex(base, "[\uFE0E\uFE0F]", "")
    if (base %in% names(labels)) return(unname(labels[base]))
    if (stringi::stri_length(base) != 1L) return("unknown")
    hit <- names(groups)[vapply(groups, function(g) any(stringi::stri_detect_fixed(g, base)),
                               logical(1))]
    if (length(hit)) hit[1] else "unknown"
  }
  input <- if ("review_api" %in% names(final)) final$review_api else final$review
  if (!"review_api" %in% names(final))
    notes <- c(notes, "review_api absent: emoji counts use original text, not lightly cleaned text.")
  input <- as.character(input)
  input[is.na(input)] <- ""
  # Same exclusions as clean_data.R: checkbox templates and repeated plain
  # black hearts used for censorship are not counted as emojis.
  input <- stringi::stri_replace_all_regex(input, "(?:\u2665(?![\uFE0E\uFE0F])){2,}|[\u2610-\u2612]", " ")
  graphemes <- stringi::stri_split_boundaries(input, type = "character")
  found <- lapply(graphemes, function(g) {
    keep <- g %in% names(labels) | stringi::stri_detect_regex(
      g, "[\\p{Extended_Pictographic}\\p{Regional_Indicator}\\x{20E3}]") %in% TRUE
    g[keep]
  })
  all <- unlist(found, use.names = FALSE)
  syms <- unique(all)
  inventory <- data.frame(emoji = as.character(syms),
    category = vapply(syms, category, character(1), USE.NAMES = FALSE),
    n = tabulate(match(all, syms), nbins = length(syms)), stringsAsFactors = FALSE)
  inventory$codepoint <- vapply(enc2utf8(inventory$emoji), function(x)
    paste(sprintf("U+%04X", utf8ToInt(x)), collapse = "+"), character(1))
  inventory <- inventory[order(-inventory$n, inventory$category), , drop = FALSE]
  if (nrow(inventory)) {
    categories <- aggregate(n ~ category, data = inventory, FUN = sum)
    categories <- categories[order(-categories$n), , drop = FALSE]
    categories$percentage <- pct(categories$n, sum(categories$n))
  } else categories <- data.frame(category = character(), n = integer(), percentage = numeric())
  if ("emoji_count" %in% names(final) &&
      sum(lengths(found)) != sum(num(final$emoji_count), na.rm = TRUE))
    notes <- c(notes, paste("Recount differs from saved emoji_count:",
      sum(lengths(found)), "versus", sum(num(final$emoji_count), na.rm = TRUE),
      "(check definitions, API fallback text and cleaning version)."))
  list(symbols = inventory, categories = categories, per_review = lengths(found), notes = notes,
       lookup = if (is.na(csv)) "dictionary definitions (if available)" else csv)
}

# Plot settings 
#for consistent colors and themes in the exploratory data analysis plots, defining color palettes for recommendations and sample types, and a custom ggplot2 theme for styling the plots.
rec_colors <- c("Recommended" = "#247866", "Not recommended" = "#B84D56", "Unknown" = "#8B939D")
sample_colors <- c("Steam total" = "#61788C", "Raw sample" = "#8B9EB0", "Retained sample" = "#247866")
eda_theme <- function() {
  theme_minimal(base_size = 12) +
    theme(plot.title = element_text(face = "bold", size = 15, colour = "#23364A"),
          plot.subtitle = element_text(size = 10, colour = "#52677A"),
          plot.caption = element_text(size = 9, colour = "#52677A", hjust = 0),
          axis.title = element_text(face = "bold", size = 11),
          panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
          legend.position = "bottom", legend.title = element_blank(),
          plot.margin = margin(12, 16, 12, 12))
}

# so that the exploratory analysis can be run from the project root folder, and the results will be saved in the 03_report folder, 
#including a text report and graphs.
write_eda_report <- function(path, lines) {
  begin <- " TASK 4: EXPLORATORY DATA ANALYSIS "
  end <- " END TASK 4 "
  old <- if (file.exists(path)) readLines(path, encoding = "UTF-8", warn = FALSE) else character()
  starts <- which(old == begin); ends <- which(old == end)
  if (length(starts) != length(ends) || length(starts) > 1 ||
      (length(starts) == 1 && ends[1] <= starts[1]))
    stop("Existing Task 4 markers in reports.txt are inconsistent. Back up the report and fix the markers.")
  block <- c(begin, lines, end)
  if (length(starts)) {
    before <- if (starts[1] > 1) old[seq_len(starts[1] - 1)] else character()
    after <- if (ends[1] < length(old)) old[seq.int(ends[1] + 1, length(old))] else character()
    block <- c(before, block, after)
  } else block <- c(old, if (length(old)) "", block)
  writeLines(enc2utf8(block), path, useBytes = TRUE)
}

# this is to run the exploratory analysis, reading the necessary data files, performing checks, and generating a report with graphs and statistics.
run_exploratory_analysis <- function(root = eda_project_root()) {
  root <- normalizePath(root, mustWork = TRUE)
  old_options <- options(width = 160, max.print = .Machine$integer.max)
  on.exit(options(old_options), add = TRUE)
  paths <- c(
    top100 = first_file(root, c("01_data/raw/top100.RData", "01_data/top100.RData", "02_data/raw/top100.RData")),
    gamesummary = first_file(root, c("01_data/raw/gamesummary.RData", "01_data/gamesummary.RData")),
    gamereviews = first_file(root, c("01_data/raw/gamereviews.RData", "01_data/gamereviews.RData")),
    reviews_final = first_file(root, c("01_data/processed/reviews_final.RData", "01_data/reviews_final.RData")))
  top100 <- read_rdata(paths[["top100"]], "top100")$data
  gamesummary <- read_rdata(paths[["gamesummary"]], "gamesummary")$data
  gamereviews <- read_rdata(paths[["gamereviews"]], c("gamereviews", "game.rev"))$data
  cleaned <- read_rdata(paths[["reviews_final"]], "reviews_final")
  reviews_final <- cleaned$data
  if (!all(vapply(list(top100, gamesummary, gamereviews, reviews_final), is.data.frame, logical(1))))
    stop("Expected four data.frames in the saved RData files.")
  if (!nrow(gamesummary) || !nrow(gamereviews) || !nrow(reviews_final))
    stop("Game summary, raw and retained reviews must be nonempty.")
  if (nrow(gamesummary) != 1L) stop("gamesummary should contain one game.")
  for (d in list(gamereviews, reviews_final)) {
    if (!all(c("recommendationid", "review", "voted_up") %in% names(d)))
      stop("Review data must contain recommendationid, review and voted_up.")
  }
  if (!"review_clean" %in% names(reviews_final)) stop("Run cleaning first: review_clean is missing.")
  if (anyNA(reviews_final$review_clean) || any(!nzchar(trimws(reviews_final$review_clean))))
    stop("reviews_final contains empty dictionary text. Check the cleaning output.")

  alignment <- check_alignment(gamereviews, reviews_final)
  if (startsWith(alignment, "Unable")) warning(alignment, call. = FALSE)

  report_dir <- file.path(root, "03_report")
  if (!dir.exists(report_dir) && dir.exists(file.path(root, "report"))) report_dir <- file.path(root, "report")
  graph_dir <- file.path(report_dir, "graphs")
  dir.create(graph_dir, recursive = TRUE, showWarnings = FALSE)
  report_file <- file.path(report_dir, "reports.txt")

  # Build a single text report and a list of the graphics written this run.
  lines <- character()
  graph_files <- character()
  add <- function(...) lines <<- c(lines, paste0(...))
  section <- function(title, x) {
    add("\n", title)
    if (nrow(x)) lines <<- c(lines, capture.output(print(x, row.names = FALSE, digits = 5)))
    else add("(no observations)")
  }
  save_plot <- function(name, plot, width = 8, height = 5) {
    path <- file.path(graph_dir, paste0("task4_", name, ".png"))
    plot <- plot + eda_theme()
    if (name == "04_review_volume")
      plot <- plot + theme(axis.text.x = element_text(angle = 25, hjust = 1))
    ggsave(path, plot = plot, width = width, height = height,
           units = "in", dpi = 300, bg = "white")
    graph_files <<- c(graph_files, basename(path))
    message("Saved graph: ", basename(path))
  }
  label <- function(name, default = "Not available") {
    value <- col_or_na(gamesummary, name)[1]
    if (length(value) == 0 || is.na(value) || !nzchar(as.character(value))) default else as.character(value)
  }
  scalar <- function(name) num(col_or_na(gamesummary, name))[1]
  game_name <- label(c("name", "game_name"), "Selected game")
  appid <- label(c("appid", "app_id"))
  add("GAME: ", game_name)
  section("A. Saved sources (no new data collection)",
    data.frame(dataset = names(paths),
      rows = c(nrow(top100), nrow(gamesummary), nrow(gamereviews), nrow(reviews_final)),
      columns = c(ncol(top100), ncol(gamesummary), ncol(gamereviews), ncol(reviews_final))))
  add(alignment)
  add("\nB. Game profile")
  for (field in names(gamesummary)) add(field, ": ", label(field))
  add("The required_age field is Steam metadata, not necessarily a formal age certification.")
  add("SteamSpy ownership is an estimated range, not measured owners or active players.")
  add("total_recs_store is a separate store metric; use total_positive_steam and total_negative_steam for reviews.")

  # Locate the game in the top-100 snapshot without assuming a rank from row order.
  ids <- as.character(col_or_na(top100, c("appid", "app_id", "steam_appid", "id")))
  names_top <- as.character(col_or_na(top100, c("name", "game", "game_name", "gamename", "title")))
  matches <- which(!is.na(ids) & ids == appid)
  if (!length(matches)) matches <- which(!is.na(names_top) &
                                          tolower(trimws(names_top)) == tolower(trimws(game_name)))
  add("\nC. Context: top100 snapshot")
  add("Rows in top100: ", nrow(top100), "; columns: ", paste(names(top100), collapse = ", "))
  if (length(matches)) {
    add("Matched game row(s): ", paste(matches, collapse = ", "), " (row positions, not necessarily ranks)")
    section("Matched records", top100[matches, , drop = FALSE])
  } else {
    add("No exact app ID or game-name match found in this saved top100 snapshot.")
    add("This is not evidence that the game is unpopular. A rank cannot be inferred.")
  }

  # Corpus size and recommendation percentages, three distinct denominators.
  raw <- review_metrics(gamereviews, "Raw sample")
  retained <- review_metrics(reviews_final, "Retained sample")
  sample_levels <- c("Steam total", "Raw sample", "Retained sample")
  rec <- rbind(recommendation_table(raw$recommendation, "Raw sample"),
                recommendation_table(retained$recommendation, "Retained sample"))
  steam_total <- scalar("total_reviews_steam")
  steam_pos <- scalar("total_positive_steam")
  steam_neg <- scalar("total_negative_steam")
  valid_steam <- all(is.finite(c(steam_total, steam_pos, steam_neg))) && steam_total > 0 &&
    all(c(steam_pos, steam_neg) >= 0) && steam_pos + steam_neg <= steam_total
  if (valid_steam) {
    n <- c(steam_pos, steam_neg, steam_total - steam_pos - steam_neg)
    rec <- rbind(data.frame(sample = "Steam total", recommendation = rec_levels,
      n = n, percentage = pct(n, steam_total)), rec)
  } else add("Steam aggregate counts unavailable/inconsistent; omitted from comparison.")
  stopifnot(sum(rec$n[rec$sample == "Raw sample"]) == nrow(raw),
            sum(rec$n[rec$sample == "Retained sample"]) == nrow(retained))
  rec$sample <- factor(rec$sample, levels = sample_levels)
  rec$recommendation <- factor(rec$recommendation, levels = rec_levels)
  section("D1. Recommendation counts and percentages (denominator = all rows per sample)", rec)
  known <- do.call(rbind, lapply(split(rec, rec$sample, drop = TRUE), function(r) {
    data.frame(sample = as.character(r$sample[1]), known_n = sum(r$n[r$recommendation != "Unknown"]),
      positive_pct_known = pct(sum(r$n[r$recommendation == "Recommended"]),
                               sum(r$n[r$recommendation != "Unknown"])))
  }))
  section("D2. Positive share among known recommendation labels", known)
  add("Change in positive share after cleaning (percentage points, all records): ",
      round(rec$percentage[rec$sample == "Retained sample" & rec$recommendation == "Recommended"] -
              rec$percentage[rec$sample == "Raw sample" & rec$recommendation == "Recommended"], 2))
  add("The collected reviews are a snapshot/sample, not the entire Steam review population or a random sample.")
  a <- attrition_table(nrow(raw), nrow(retained), cleaned$env)
  stopifnot(a$n[1] == sum(a$n[-1]))
  section("D3. Row attrition (exclusion categories are mutually exclusive)", a)

  # Recommendation bar chart with both n and %. Unknown labels remain visible.
  plot_rec <- rec
  plot_rec$label <- ifelse(plot_rec$n > 0,
    paste0(count_label(plot_rec$n), "\n", percent_label(plot_rec$percentage)), "")
  dodge <- position_dodge(width = .8)
  save_plot("01_recommendations", ggplot(plot_rec, aes(sample, percentage, fill = recommendation)) +
    geom_col(position = dodge, width = .72) +
    geom_text(aes(label = label), position = dodge, vjust = -.25, size = 3.2, lineheight = .95) +
    scale_fill_manual(values = rec_colors, drop = TRUE) +
    scale_y_continuous(breaks = seq(0, 100, 25), labels = function(x) paste0(x, "%"),
                       limits = c(0, 115), expand = expansion(mult = c(0, .01))) +
    labs(title = "Steam recommendations: population and samples",
         subtitle = "Counts and shares within each dataset", x = NULL, y = "Share of reviews",
         caption = "voted_up is a recommendation, not a computed sentiment label."), 9, 5.2)

  # The bars show remaining rows, not independent counts for each exclusion.
  losses <- a$n[-c(1, nrow(a))]
  stage <- data.frame(stage = c("Collected", paste0("After: ", a$step[-c(1, nrow(a))])),
                      remaining = c(a$n[1], a$n[1] - cumsum(losses)),
                      lost = c(0, losses))
  stage$stage <- factor(stage$stage, levels = rev(stage$stage))
  stage$label <- paste0(count_label(stage$remaining), " (",
                        percent_label(pct(stage$remaining, a$n[1])), ")",
                        ifelse(stage$lost > 0, paste0("; -", count_label(stage$lost)), ""))
  save_plot("02_cleaning_attrition", ggplot(stage, aes(stage, remaining)) +
    geom_col(fill = "#247866", width = .64) +
    geom_text(aes(label = label), hjust = -.06, size = 3.5) + coord_flip(clip = "off") +
    scale_y_continuous(expand = expansion(mult = c(0, .35)), labels = scales::label_number(big.mark = ",")) +
    labs(title = "Reviews remaining after cleaning", subtitle = "Sequential row exclusions",
         x = NULL, y = "Number of reviews", caption = "Reasons come from the saved cleaning audit when available."), 9.5, 4.5)

  # Data quality: missing metadata, missing text, duplicated IDs, flagged rows.
  miss <- missing_table(gamereviews)
  miss$percentage <- pct(miss$missing, nrow(gamereviews))
  section("E1. Missing raw metadata (NA only)", miss)
  raw_text <- as.character(gamereviews$review)
  blank <- is.na(raw_text) | !nzchar(stringi::stri_trim_both(raw_text), keepNA = TRUE)
  raw_id <- trimws(as.character(gamereviews$recommendationid))
  usable_id <- !is.na(raw_id) & nzchar(raw_id)
  raw_authors <- as.character(col_or_na(gamereviews, "author_steamid"))
  raw_authors <- raw_authors[!is.na(raw_authors) & nzchar(trimws(raw_authors))]
  add("\nMissing or blank original text: ", sum(blank, na.rm = TRUE))
  add("Duplicate nonblank recommendation IDs (repeated rows beyond first): ",
      sum(duplicated(raw_id[usable_id])))
  add("Missing/blank recommendation IDs: ", sum(!usable_id))
  add("Distinct known reviewer IDs in raw sample: ", length(unique(raw_authors)))
  add("Inconsistent playtime pairs (at-review time > total): raw ", sum(raw$inconsistent_playtime),
      "; retained ", sum(retained$inconsistent_playtime), ". Excluded from playtime summaries only.")
  flags <- grep("_flag$", names(reviews_final), value = TRUE)
  if (length(flags)) section("E2. Flagged retained observations (screening indicators, not verified spam or language)",
    data.frame(flag = flags, n = vapply(reviews_final[flags], function(x) sum(x %in% TRUE), numeric(1))))
  miss$variable <- factor(miss$variable, levels = miss$variable[order(miss$percentage, decreasing = FALSE)])
  save_plot("03_missingness", ggplot(miss, aes(variable, percentage)) +
    geom_col(fill = "#71869A", width = .65) +
    geom_text(aes(label = paste0(round(percentage, 1), "% (", count_label(missing), ")")),
              hjust = -.05, size = 3.05) +
    coord_flip(clip = "off") +
    scale_y_continuous(limits = c(0, 123), breaks = seq(0, 100, 25),
                       labels = function(x) paste0(x, "%"), expand = expansion(mult = c(0, 0))) +
    labs(title = "Missing values in the raw review fields", subtitle = "All original columns, including zero missingness",
         x = NULL, y = "Share missing"), 9, 7)

  # Review dates: first/last and volume over time (all counts refer to sample).
  dates <- do.call(rbind, lapply(list(raw, retained), function(d) {
    v <- d$date[!is.na(d$date)]
    data.frame(sample = d$sample[1], valid_dates = length(v), missing_or_invalid = sum(is.na(d$date)),
      first = if (length(v)) as.character(min(v)) else NA_character_,
      last = if (length(v)) as.character(max(v)) else NA_character_)
  }))
  section("F1. Review creation dates (UTC)", dates)
  dt <- rbind(raw[, c("sample", "date")], retained[, c("sample", "date")])
  dt <- dt[!is.na(dt$date), , drop = FALSE]
  if (nrow(dt)) {
    span <- as.integer(max(dt$date) - min(dt$date))
    unit <- if (span > 120) "month" else if (span > 30) "week" else "day"
    bin <- function(x) {
      if (unit == "month") as.Date(format(x, "%Y-%m-01")) else if (unit == "week")
        x - (as.integer(format(x, "%u")) - 1L) else x
    }
    dt$period <- bin(dt$date)
    periods <- seq(min(dt$period), max(dt$period), by = unit)
    volume <- do.call(rbind, lapply(c("Raw sample", "Retained sample"), function(s) {
      data.frame(sample = s, period = periods,
        n = as.integer(table(factor(as.character(dt$period[dt$sample == s]),
                                    levels = as.character(periods)))))
    }))
    section(paste0("F2. Review volume by ", unit, " (including zero-record periods)"), volume)
    peaks <- head(volume[volume$sample == "Raw sample", ][order(
      -volume$n[volume$sample == "Raw sample"]), ], 5)
    section("F3. Five highest-volume periods in the raw sample", peaks)
    if (length(periods) > 1) {
      p <- ggplot(volume, aes(period, n, colour = sample, group = sample)) +
        geom_line(linewidth = .95) + geom_point(size = 1.6)
    } else p <- ggplot(volume, aes(period, n, colour = sample)) + geom_point(size = 4)
    save_plot("04_review_volume", p + scale_colour_manual(values = sample_colors) +
      scale_x_date(date_labels = if (unit == "month") "%b %Y" else "%d %b %Y") +
      labs(title = paste("Collected review volume by", unit),
           subtitle = "Raw versus retained reviews; dates are review creation dates (UTC)",
           x = NULL, y = "Reviews", caption = "First/last periods may be partial; this is sample volume, not all Steam activity.") +
      theme(axis.text.x = element_text(angle = 25, hjust = 1)), 9, 4.6)
  } else add("Review-volume plot skipped: no usable dates.")

  # Continuous/count variables; raw and retained summaries use real hours
  # and raw words/characters (not the transformed plot scales).
  metrics <- c(playtime_total_h = "Total playtime (hours)", playtime_at_review_h = "Playtime at review (hours)",
    last_two_weeks_h = "Playtime last two weeks (hours)", original_words = "Original review (words)",
    original_characters = "Original review (characters)", helpful_votes = "Helpful votes received",
    funny_votes = "Funny votes received", author_reviews = "Reviews written by author",
    author_games_owned = "Games owned by author")
  stats <- do.call(rbind, lapply(list(raw, retained), function(d)
    do.call(rbind, lapply(names(metrics), function(k) numeric_summary(d[[k]], metrics[[k]], d$sample[1])))))
  section("G1. Descriptive statistics; n = valid observations for each variable", stats)
  add("Playtime is in hours; total playtime refers to collection, at-review playtime to when the review was written.")
  add("Missing/negative/nonfinite numeric values are excluded from the respective summaries, not imputed.")
  add("Original review lengths include nonmissing blank reviews as zero; retained lengths are measured BEFORE cleaning.")
  if (all(is.na(raw$author_games_owned)))
    add("Games owned by author is unavailable for every raw record; no estimate or chart is produced for it.")

  clean_words <- if ("word_count_clean" %in% names(reviews_final)) nonneg(reviews_final$word_count_clean) else
                   text_metrics(reviews_final$review_clean)$words
  section("G2. Cleaned word counts", numeric_summary(clean_words, "Dictionary-cleaned tokens", "Retained sample"))
  groups <- do.call(rbind, lapply(rec_levels[1:2], function(g) {
    d <- retained[retained$recommendation == g, , drop = FALSE]
    rbind(numeric_summary(d$original_words, "Original review (words)", g),
          numeric_summary(d$original_characters, "Original review (characters)", g),
          numeric_summary(d$playtime_at_review_h, "Playtime at review (hours)", g),
          numeric_summary(d$playtime_total_h, "Total playtime (hours)", g),
          numeric_summary(d$helpful_votes, "Helpful votes", g),
          numeric_summary(d$funny_votes, "Funny votes", g))
  }))
  section("G3. Retained review characteristics by Steam recommendation", groups)

  log_scale <- scales::log1p_trans()
  play <- rbind(data.frame(time = "Total playtime", hours = retained$playtime_total_h),
                data.frame(time = "At review", hours = retained$playtime_at_review_h))
  play$time <- factor(play$time, levels = c("At review", "Total playtime"))
  play <- play[is.finite(play$hours), , drop = FALSE]
  if (nrow(play)) {
    save_plot("05_playtime_distribution", ggplot(play, aes(hours)) +
      geom_histogram(bins = 35, fill = "#247866", color = "white", linewidth = .2) +
      facet_wrap(~time, ncol = 1) +
      scale_x_continuous(trans = log_scale, labels = scales::label_number(big.mark = ",")) +
      labs(title = "How long have reviewers played Path of Exile?",
           subtitle = "Retained reviews; compare total playtime and playtime at review",
           x = "Hours (log1p scale; zero included)", y = "Reviews",
           caption = "Histograms use equal-width bins on the transformed scale."), 8, 6.3)
  } else add("Playtime plot skipped: no valid values.")

  length_data <- retained[retained$recommendation != "Unknown" & !is.na(retained$original_words), ]
  if (nrow(length_data)) {
    save_plot("06_review_length", ggplot(length_data, aes(recommendation, original_words, fill = recommendation)) +
      geom_boxplot(width = .48, outlier.alpha = .18, outlier.size = .7) +
      scale_fill_manual(values = rec_colors) +
      scale_y_continuous(trans = log_scale, labels = scales::label_number(big.mark = ",")) +
      labs(title = "Do negative reviewers write longer reviews?",
           subtitle = "Original word counts in retained reviews, grouped by Steam recommendation",
           x = NULL, y = "Original words (log1p scale)", caption = "Boxes show median and interquartile range; points are outliers.") +
      guides(fill = "none"), 7.5, 5.2)
  } else add("Review-length comparison skipped: no known recommendation/length pairs.")

  # Helpful and funny counts are usually highly skewed: show count bands and
  # percentages rather than hiding most reviews in the first histogram bin.
  bands <- c("0", "1", "2-5", "6-20", "21+")
  engagement <- do.call(rbind, lapply(c("helpful_votes", "funny_votes"), function(k) {
    x <- retained[[k]][!is.na(retained[[k]])]
    v <- cut(x, breaks = c(-Inf, .5, 1.5, 5.5, 20.5, Inf), labels = bands, right = TRUE)
    n <- as.integer(table(v))
    data.frame(kind = if (k == "helpful_votes") "Helpful votes" else "Funny votes",
      votes = factor(bands, levels = bands), n = n, percentage = pct(n, sum(n)))
  }))
  section("G4. Votes received: count bands in retained sample", engagement)
  if (any(is.finite(engagement$percentage))) {
    engagement <- engagement[is.finite(engagement$percentage), ]
    save_plot("07_helpful_funny_votes", ggplot(engagement, aes(votes, percentage, fill = kind)) +
      geom_col(width = .67, show.legend = FALSE) +
      geom_text(aes(label = paste0(round(percentage, 1), "%")), vjust = -.4, size = 3.4) +
      facet_wrap(~kind, ncol = 1) +
      scale_fill_manual(values = c("Helpful votes" = "#247866", "Funny votes" = "#647AAB")) +
      scale_y_continuous(limits = c(0, 112), breaks = seq(0, 100, 25),
                         labels = function(x) paste0(x, "%")) +
      labs(title = "Helpfulness and funny votes", subtitle = "Share of retained reviews with valid vote counts",
           x = "Votes received", y = "Share of reviews"), 7.7, 6)
  } else add("Engagement plot skipped: no valid helpful/funny votes.")

  experienced <- retained[!is.na(retained$author_reviews), , drop = FALSE]
  if (nrow(experienced)) {
    save_plot("08_reviewer_experience", ggplot(experienced, aes(author_reviews)) +
      geom_histogram(bins = 30, fill = "#647AAB", colour = "white", linewidth = .2) +
      scale_x_continuous(trans = log_scale, labels = scales::label_number(big.mark = ",")) +
      labs(title = "Review-writing experience of authors", subtitle = "Number of reviews written by each retained review's author",
           x = "Author's reviews (log1p scale)", y = "Sample reviews",
           caption = "Each observation is a review, not necessarily a distinct author."), 8, 4.8)
  } else add("Reviewer-experience plot skipped: no author_num_reviews values.")

  # Emoji frequency/category, measured on the retained review text.
  emoji <- emoji_inventory(reviews_final, root)
  section("H1. Emoji occurrence and review prevalence", data.frame(
    sample_n = nrow(retained), reviews_with_emoji = sum(emoji$per_review > 0),
    pct_reviews_with_emoji = pct(sum(emoji$per_review > 0), nrow(retained)),
    emoji_occurrences = sum(emoji$per_review), unique_symbols = nrow(emoji$symbols)))
  add("Emoji lookup: ", emoji$lookup)
  add("Counts measure observed grapheme clusters, not frequencies from the reference CSV.")
  add("Categories are context-dependent meaning labels, not sentiment predictions.")
  if (length(emoji$notes)) for (note in emoji$notes) add(note)
  section("H2. Observed emoji categories", emoji$categories)
  section("H3. Individual emoji frequencies (complete)", emoji$symbols)
  if (nrow(emoji$categories)) {
    categories <- emoji$categories
    categories$category <- factor(categories$category, levels = rev(categories$category))
    save_plot("09_emoji_categories", ggplot(categories, aes(category, n)) +
      geom_col(fill = "#647AAB", width = .66) +
      geom_text(aes(label = paste0(n, " (", round(percentage, 1), "%)")), hjust = -.08, size = 3.5) +
      coord_flip(clip = "off") + scale_y_continuous(expand = expansion(mult = c(0, .26))) +
      labs(title = "Emoji meaning categories", subtitle = "Actual emoji occurrences in the retained reviews",
           x = NULL, y = "Occurrences", caption = "Unknown and non-emotional categories are retained."), 8, 5.6)
    popular <- head(emoji$symbols, 15)

        # Display actual emojis alongside their categories
        emoji_labels <- paste0(popular$emoji, " | ", popular$category)

        popular$symbol <- factor(
        emoji_labels,
        levels = rev(emoji_labels)
        )

    save_plot("10_emoji_frequency", ggplot(popular, aes(symbol, n)) +
      geom_col(fill = "#8B6BB2", width = .65) +
      geom_text(aes(label = n), hjust = -.12, size = 3.5) +
      coord_flip() + scale_y_continuous(expand = expansion(mult = c(0, .14))) +
      labs(title = "Most frequent individual emojis", subtitle = "Up to 15 observed symbols; Unicode code points identify each emoji",
           x = NULL, y = "Occurrences", caption = "See the full emoji symbols and categories in reports.txt."), 9.5, 6.8)
  } else add("Emoji plots skipped: no counted emojis in the retained sample.")

  # common words in recommended vs nonrecommended
  # reviews. These are counts of dictionary-cleaned words, not sentiment scores.
  tokens <- stringi::stri_split_regex(as.character(reviews_final$review_clean), "\\s+", omit_empty = TRUE)
  common <- do.call(rbind, lapply(rec_levels[1:2], function(g) {
    w <- unlist(tokens[retained$recommendation == g], use.names = FALSE)
    w <- w[!is.na(w) & nzchar(w)]
    t <- head(sort(table(w), decreasing = TRUE), 12)
    if (!length(t)) return(data.frame(group = character(), word = character(), n = integer(),
                                     rate_per_1000 = numeric()))
    data.frame(group = g, word = names(t), n = as.integer(t),
               rate_per_1000 = 1000 * as.integer(t) / length(w))
  }))
  section("I. Frequent dictionary-cleaned words by recommendation (descriptive, not sentiment)", common)
  if (nrow(common)) {
    common$term <- paste(common$word, common$group, sep = "___")
    common$term <- factor(common$term, levels = common$term[order(common$rate_per_1000)])
    save_plot("11_common_words", ggplot(common, aes(rate_per_1000, term, fill = group)) +
      geom_col(width = .68, show.legend = FALSE, orientation = "y") +
      facet_wrap(~group, scales = "free_y", ncol = 2) +
      scale_y_discrete(labels = function(x) sub("___.*$", "", x)) +
      scale_fill_manual(values = rec_colors) +
      labs(title = "Common words by Steam recommendation", subtitle = "Top 12 words per group; normalized per 1,000 cleaned tokens",
           x = "Occurrences per 1,000 tokens", y = NULL,
           caption = "Word frequency is not proof of positive/negative sentiment or a causal effect."), 10, 5.6)
  }

  # List figures and interpretation cautions inside the one combined report.
  add("\nJ. Figures generated in this run")
  for (f in graph_files) add("graphs/", f)
  add("\nK. Interpretation notes")
  add("Use this report for numerical results; do not copy old hardcoded sample counts.")
  add("Raw and retained samples are linked, not independent groups. Large differences after cleaning may indicate selection bias.")
  add("Recommendation (voted_up) precedes sentiment scoring. Do not call it a predicted sentiment or treat it as perfect ground truth.")
  add("Descriptive comparisons do not establish causal relationships. Task 5 will quantify sentiment and investigate associations.")
  add("The collection requested recent reviews; it is not a probability sample of all Steam reviews.")
  add("Graph dates and distributions refer to the collected sample; do not claim changes in total Steam activity.")
  add("R version: ", R.version.string)
  write_eda_report(report_file, lines)
  # Remove only obsolete graphics with names owned by this script, if an

  expected_graphs <- paste0("task4_", c("01_recommendations", "02_cleaning_attrition", "03_missingness",
    "04_review_volume", "05_playtime_distribution", "06_review_length", "07_helpful_funny_votes",
    "08_reviewer_experience", "09_emoji_categories", "10_emoji_frequency", "11_common_words"), ".png")
  stale <- setdiff(expected_graphs, graph_files)
  if (length(stale)) unlink(file.path(graph_dir, stale))

  cat("\nTask 4 completed for ", game_name, "\n", sep = "")
  print(rec, row.names = FALSE)
  print(a, row.names = FALSE)
  print(dates, row.names = FALSE)
  cat("\nCombined report: ", report_file, "\n", length(graph_files),
      " figure(s) in: ", graph_dir, "\n", sep = "")
  invisible(list(game = gamesummary, top100_match = top100[matches, , drop = FALSE],
    recommendations = rec, attrition = a, dates = dates, descriptive = stats,
    by_recommendation = groups, emoji = emoji, figures = graph_files))
}

# Allows sourcing just the functions for tests, without touching any data.
if (!isTRUE(if (exists("EDA_FUNCTIONS_ONLY", inherits = TRUE)) EDA_FUNCTIONS_ONLY else FALSE))
  eda_result <- run_exploratory_analysis()
