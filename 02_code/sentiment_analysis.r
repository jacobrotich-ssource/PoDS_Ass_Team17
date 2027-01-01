# Task 5 - Sentiment analysis of Path of Exile reviews
# Input:  01_data/processed/reviews_final.RData
# Output: reviews_sentiment.RData / .csv, reports.txt, annd graphs/ figures.

# First run: install.packages(c("tidytext", "syuzhet", "httr2", "ggplot2"))

RUN_ROBERTA <- FALSE      # Reuse completed cache; TRUE only to request missing predictions
API_BATCH_SIZE <- 24L     # smaller batches reduce the load 
API_MAX_NEW_TEXTS <- Inf  # try with smaller batch; Inf for the full dataset
API_URL <- "https://aidaho-edu.uni-hohenheim.de/sentiment/predict"

required <- c("syuzhet", "ggplot2", if (RUN_ROBERTA) "httr2") 
missing_packages <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_packages))
  stop("Install missing packages: ", paste(missing_packages, collapse = ", "))
library(ggplot2)

# Project paths and small helpers 
sentiment_root <- function() {
  dirs <- c(".", "..", "../..")
  ok <- dir.exists(file.path(dirs, "01_data")) & dir.exists(file.path(dirs, "02_code"))
  if (!any(ok)) stop("Open the R project folder containing 01_data and 02_code.")
  normalizePath(dirs[which(ok)[1]], mustWork = TRUE)
}
first_existing <- function(root, candidates) {
  paths <- file.path(root, candidates)
  hit <- paths[file.exists(paths) & !dir.exists(paths)]
  if (length(hit)) hit[1] else NA_character_
}
percentage <- function(n, total) {
  ans <- 100 * n / total
  ans[!is.finite(ans)] <- NA_real_
  ans
}
# Safe mean and median that ignore non-finite values, returning NA if none remain.
safe_mean <- function(x) if (length(x[is.finite(x)])) mean(x[is.finite(x)]) else NA_real_
safe_median <- function(x) if (length(x[is.finite(x)])) median(x[is.finite(x)]) else NA_real_

# A review with no matched polarity words is not automatically neutral.
# NA means that the dictionary provided no evidence for a score.
normalise_score <- function(pos, neg) {
  total <- pos + neg
  ans <- (pos - neg) / total
  ans[!is.finite(ans)] <- NA_real_
  ans
}
# Labels  assigned only when the dictionary provides evidence for a polarity.
polarity_label <- function(pos, neg) {
  ans <- rep("no_match", length(pos))
  known <- !is.na(pos) & !is.na(neg) & pos + neg > 0
  ans[known & pos > neg] <- "positive"
  ans[known & pos < neg] <- "negative"
  ans[known & pos == neg] <- "neutral"
  ans[is.na(pos) | is.na(neg)] <- "unavailable"
  ans
}
# Convert Steam's voted_up column to a simple positive/negative label.
steam_label <- function(x) {
  x <- tolower(trimws(as.character(x)))
  ans <- rep(NA_character_, length(x))
  ans[x %in% c("true", "t", "1", "yes")] <- "positive"
  ans[x %in% c("false", "f", "0", "no")] <- "negative"
  ans
}

# 2. Manual Bing 
# Prefer the original positive/negative word lists if the team has them.
# tidytext includes the Bing Liu lexicon, so it is a useful offline fallback.
read_bing_words <- function(path) {
  x <- readLines(path, encoding = "latin1", warn = FALSE)
  x <- tolower(trimws(x))
  unique(x[nzchar(x) & !grepl("^[;#]", x)])
}
# The original Bing Liu lexicon has a few ambiguous entries that appear in both lists.
load_bing <- function(root) {
  folders <- c("01_data/dictionaries", "02_code/dictionaries.R",
               "02_code/dictionaries_R", "02_code/R/dictionaries_R", "dictionaries")
  pos <- first_existing(root, as.vector(outer(folders,
    c("positive-words.txt", "positive_words.txt", "positive.txt"), file.path)))
  neg <- first_existing(root, as.vector(outer(folders,
    c("negative-words.txt", "negative_words.txt", "negative.txt"), file.path)))
  if (xor(is.na(pos), is.na(neg)))
    stop("Only one Bing word list was found. Supply both positive and negative lists.")
  if (!is.na(pos)) {
    positive <- read_bing_words(pos); negative <- read_bing_words(neg)
    origin <- paste("Local Bing lists:", pos, "and", neg)
  } else { # fallback to tidytext if the original lists are missing
    if (!requireNamespace("tidytext", quietly = TRUE))
      stop("Install tidytext or place both original Bing word lists in 01_data/dictionaries.")
    lex <- tidytext::get_sentiments("bing")
    positive <- unique(as.character(lex$word[lex$sentiment == "positive"]))
    negative <- unique(as.character(lex$word[lex$sentiment == "negative"]))
    origin <- "tidytext::get_sentiments('bing') (included Bing Liu lexicon)"
  }
  # Ambiguous entries are not counted twice. Normally the lists do not overlap.
  overlap <- intersect(positive, negative)
  positive <- setdiff(positive, overlap); negative <- setdiff(negative, overlap)
  if (!length(positive) || !length(negative)) stop("Bing word lists are empty or invalid.")
  list(positive = positive, negative = negative, overlap = overlap, source = origin)
}

# Each token occurrence is counted separately: "good good" has 2 hits.
# Flip the polarity only when "not" immediately precedes a sentiment word.
# This intentionally implements the simple negation rule in the course.
manual_bing_one <- function(tokens, positive, negative) {
  if (!length(tokens)) return(c(pos_raw = 0, neg_raw = 0, pos = 0, neg = 0, flipped = 0))
  values <- as.integer(tokens %in% positive) - as.integer(tokens %in% negative)
  previous <- c("", head(tokens, -1))
  flip <- previous == "not" & values != 0
  adjusted <- values
  adjusted[flip] <- -adjusted[flip]
  c(pos_raw = sum(values == 1), neg_raw = sum(values == -1),
    pos = sum(adjusted == 1), neg = sum(adjusted == -1), flipped = sum(flip))
}

# 3. Understand the Syuzhet Bing implementation 
# The public get_sentiment() result is the package's raw score.
# Reconstruct its counts with its OWN lexicon, both by distinct word and by
# occurrence. This identifies the installed version's treatment of repeats.
package_bing_counts <- function(tokens, dictionary, distinct = TRUE) {
  p <- table(dictionary$word[dictionary$value == 1])
  n <- table(dictionary$word[dictionary$value == -1])
  count_pos <- setNames(as.numeric(p), names(p))
  count_neg <- setNames(as.numeric(n), names(n))
  t(vapply(tokens, function(w) {
    if (distinct) w <- unique(w)
    c(pos = sum(count_pos[w], na.rm = TRUE),
      neg = sum(count_neg[w], na.rm = TRUE))
  }, c(pos = 0, neg = 0)))
}
same_score <- function(a, b) !is.na(a) & !is.na(b) & abs(a - b) < 1e-8

# 4. RoBERTa - request, validate and cache 
# The API returns one label and confidence per text, in input order.
# Only review_api is sent.
parse_roberta <- function(body, expected_n) {
  if (!is.list(body) || length(body) != expected_n)
    stop("API response length does not match the submitted batch.")
  result <- lapply(body, function(x) {
    if (!is.list(x) || !is.character(x$label) || length(x$label) != 1L ||
        !is.numeric(x$score) || length(x$score) != 1L)
      stop("API returned an unexpected label/score structure.")
    label <- tolower(trimws(x$label))
    score <- x$score
    if (!label %in% c("positive", "negative", "neutral") ||
        !is.finite(score) || score < 0 || score > 1)
      stop("API returned an invalid label or confidence.")
    data.frame(label = label, confidence = score, stringsAsFactors = FALSE)
  })
  do.call(rbind, result)
}

request_roberta <- function(text, url) {
  # An unnamed list preserves a JSON array, even for a single-review batch.
  req <- httr2::request(url) |>
    httr2::req_body_json(list(text = unname(as.list(enc2utf8(text))))) |>
    httr2::req_timeout(120) |>
    httr2::req_retry(max_tries = 3, retry_on_failure = TRUE,
                    is_transient = function(resp)
                      httr2::resp_status(resp) %in% c(429, 500, 502, 503, 504)) |>
    httr2::req_error(is_error = function(resp) FALSE)
  response <- tryCatch(httr2::req_perform(req), error = function(e) e)
  if (inherits(response, "error"))
    return(list(ok = FALSE, status = NA_integer_, error = conditionMessage(response)))
  status <- httr2::resp_status(response)
  if (status < 200 || status >= 300)
    return(list(ok = FALSE, status = status, error = paste("HTTP", status)))
  parsed <- tryCatch(parse_roberta(httr2::resp_body_json(response, simplifyVector = FALSE),
                                  length(text)), error = function(e) e)
  if (inherits(parsed, "error"))
    return(list(ok = FALSE, status = status, error = conditionMessage(parsed)))
  list(ok = TRUE, data = parsed)
}

run_roberta <- function(text, cache_file, url = API_URL, run = RUN_ROBERTA,
                        batch_size = API_BATCH_SIZE, max_new = API_MAX_NEW_TEXTS) {
  text <- enc2utf8(as.character(text))
  usable <- !is.na(text) & nzchar(trimws(text))
  empty <- data.frame(text = character(), label = character(), confidence = numeric())
  cache <- list(endpoint = url, predictions = empty)
  if (file.exists(cache_file)) {
    cache <- readRDS(cache_file)
    if (!is.list(cache) || !identical(cache$endpoint, url) ||
        !is.data.frame(cache$predictions) ||
        !all(c("text", "label", "confidence") %in% names(cache$predictions)))
      stop("RoBERTa cache has an unexpected format or endpoint. Back it up before resetting it.")
    p <- cache$predictions
    if (anyNA(p$text) || anyDuplicated(p$text) ||
        !all(p$label %in% c("positive", "negative", "neutral")) ||
        any(!is.finite(p$confidence) | p$confidence < 0 | p$confidence > 1))
      stop("RoBERTa cache contains invalid predictions. Back it up before resetting it.")
  }
  cached_before <- sum(usable & text %in% cache$predictions$text)
  todo <- unique(text[usable & !text %in% cache$predictions$text])
  n_needed <- length(todo)
  if (!is.infinite(max_new)) todo <- head(todo, max(0, as.integer(max_new)))
  failed <- character()
  messages <- character()
  new_count <- 0L
  aborted <- FALSE

  # Save every successful batch so an interrupted run resumes where it stopped.
  checkpoint <- function() {
    cache$updated_at <<- as.character(Sys.time())
    tmp <- paste0(cache_file, ".tmp")
    saveRDS(cache, tmp, compress = FALSE)
    if (!file.copy(tmp, cache_file, overwrite = TRUE))
      stop("Could not save RoBERTa checkpoint: ", cache_file)
    unlink(tmp)
  }
  # A too-large / rejected batch is split instead of discarding all its reviews.
  # Stop on other persistent failures (e.g. authentication or server outage).
  send_batch <- function(batch) {
    if (aborted) return(invisible(NULL))
    result <- request_roberta(batch, url)
    if (isTRUE(result$ok)) {
      cache$predictions <<- rbind(cache$predictions,
        data.frame(text = batch, result$data, stringsAsFactors = FALSE))
      new_count <<- new_count + length(batch)
      checkpoint()
      message("RoBERTa: ", new_count, " new unique texts saved.")
      Sys.sleep(.2)
    } else if (result$status %in% c(413L, 422L) && length(batch) > 1L) {
      mid <- floor(length(batch) / 2)
      send_batch(batch[seq_len(mid)])
      send_batch(batch[seq.int(mid + 1L, length(batch))])
    } else if (result$status %in% c(413L, 422L)) {
      failed <<- c(failed, batch)
      messages <<- c(messages, paste(result$error, "- individual review rejected; not truncated."))
      # Avoid thousands of single-text requests if the API schema has changed.
      if (length(failed) >= 5L) {
        aborted <<- TRUE
        messages <<- c(messages, "Stopped after five individually rejected texts.")
      }
    } else {
      messages <<- c(messages, paste("API stopped:", result$error))
      aborted <<- TRUE
    }
    invisible(NULL)
  }

  if (run && length(todo)) {
    stopifnot(length(batch_size) == 1L, is.finite(batch_size), batch_size >= 1)
    message("Requesting ", length(todo), " uncached unique reviews in batches of ", batch_size, ".")
    for (i in seq.int(1L, length(todo), by = as.integer(batch_size))) {
      send_batch(todo[i:min(length(todo), i + as.integer(batch_size) - 1L)])
      if (aborted) break
    }
  } else if (!run) messages <- c(messages, "New API requests disabled; cached predictions only.")

  matched <- match(text, cache$predictions$text)
  status <- rep("not_attempted", length(text))
  status[!usable] <- "empty_text"
  status[usable & text %in% failed] <- "rejected"
  status[!is.na(matched)] <- "ok"
  predictions <- data.frame(
    roberta_label = cache$predictions$label[matched],
    roberta_confidence = cache$predictions$confidence[matched],
    roberta_status = status, stringsAsFactors = FALSE)
  if (aborted) warning("RoBERTa incomplete. Dictionary analyses and cached results will still be saved.",
                       call. = FALSE)
  list(data = predictions, cached_rows = cached_before, unique_needed = n_needed,
       new_unique = new_count, messages = unique(messages),
       cache_updated = if (is.null(cache$updated_at)) "No cached date" else cache$updated_at)
}

# Checks and summary functions --
# Small deterministic examples: these run before the actual dataset.
check_sentiment_functions <- function() {
  p <- c("good", "fun"); n <- c("bad", "awful")
  a <- manual_bing_one(c("good", "good", "not", "bad"), p, n)
  b <- manual_bing_one(c("not", "good"), p, n)
  stopifnot(a[["pos_raw"]] == 2, a[["neg_raw"]] == 1,
            a[["pos"]] == 3, a[["neg"]] == 0, a[["flipped"]] == 1,
            b[["pos"]] == 0, b[["neg"]] == 1,
            is.na(normalise_score(0, 0)), normalise_score(1, 1) == 0,
            polarity_label(0, 0) == "no_match",
            polarity_label(1, 1) == "neutral")
  parsed <- parse_roberta(list(list(label = "positive", score = .98),
                               list(label = "negative", score = .91)), 2L)
  stopifnot(identical(parsed$label, c("positive", "negative")),
            isTRUE(all.equal(parsed$confidence, c(.98, .91))),
            inherits(try(parse_roberta(list(list(label = "positive", score = .98)), 2L), silent = TRUE), "try-error"))
}
# the summary of scores is conditional on finite values, not on all reviews.
score_summary <- function(x, method) {
  v <- x[is.finite(x)]
  data.frame(method = method, n_scored = length(v), n_unscored = length(x) - length(v),
    mean = safe_mean(v), median = safe_median(v),
    sd = if (length(v) > 1) sd(v) else NA_real_,
    min = if (length(v)) min(v) else NA_real_,
    max = if (length(v)) max(v) else NA_real_)
}
binary_metrics <- function(prediction, actual, method) {
  known <- !is.na(actual)
  eligible <- known & prediction %in% c("positive", "negative")
  p <- prediction[eligible]; a <- actual[eligible]
  tp <- sum(p == "positive" & a == "positive")
  tn <- sum(p == "negative" & a == "negative")
  fp <- sum(p == "positive" & a == "negative")
  fn <- sum(p == "negative" & a == "positive")
  # All metrics are conditional on binary predictions, not on all reviews.
  pos_recall <- percentage(tp, tp + fn)
  neg_recall <- percentage(tn, tn + fp)
  data.frame(method = method, steam_known = sum(known), binary_predictions = length(p),
    coverage_pct = percentage(length(p), sum(known)),
    agreement_pct = percentage(tp + tn, length(p)),
    positive_precision_pct = percentage(tp, tp + fp),
    positive_recall_pct = pos_recall,
    negative_recall_pct = neg_recall,
    balanced_agreement_pct = (pos_recall + neg_recall) / 2,
    majority_baseline_pct = percentage(max(sum(a == "positive"), sum(a == "negative")), length(a)),
    positive_f1_pct = percentage(2 * tp, 2 * tp + fp + fn),
    negative_f1_pct = percentage(2 * tn, 2 * tn + fp + fn),
    TP = tp, TN = tn, FP = fp, FN = fn)
}

# Replace the Task 5 section without overwriting the earlier cleaning / EDA work.
write_sentiment_report <- function(path, lines) {
  begin <- " TASK 5: SENTIMENT METHODS AND COMPARISON "
  end <- "===== END TASK 5 SENTIMENT METHODS ====="
  old <- if (file.exists(path)) readLines(path, encoding = "UTF-8", warn = FALSE) else character()
  # Accept report markers with or without decorative equals signs.
  marker <- function(x) trimws(gsub("^=+|=+$", "", trimws(x)))
  a <- which(marker(old) == marker(begin)); b <- which(marker(old) == marker(end))
  if (length(a) != length(b) ||
      (length(a) && (any(b <= a) ||
                     any(head(b, -1) >= tail(a, -1)))))
    stop("Unbalanced Task 5 report markers. Back up reports.txt before correcting them.")
  block <- c(begin, lines, end)
  if (length(a)) {
    # Preserve earlier EDA and other sections. Replace duplicate Task 5 blocks.
    if (length(a) > 1) {
      backup <- paste0(path, ".before_task5_update.bak")
      if (!file.exists(backup) && !file.copy(path, backup))
        stop("Could not back up duplicate Task 5 report blocks.")
    }
    keep <- rep(TRUE, length(old))
    for (i in seq_along(a)) keep[seq.int(a[i], b[i])] <- FALSE
    before <- which(keep & seq_along(old) < a[1])
    after <- which(keep & seq_along(old) > a[1])
    block <- c(old[before], block, old[after])
  } else block <- c(old, if (length(old)) "", block)
  writeLines(enc2utf8(block), path, useBytes = TRUE)
}

# 6. Main analysis 
run_sentiment_analysis <- function(root = sentiment_root()) {
  root <- normalizePath(root, mustWork = TRUE)
  old_options <- options(width = 160, max.print = .Machine$integer.max)
  on.exit(options(old_options), add = TRUE)
  check_sentiment_functions()

  input <- first_existing(root, c("01_data/processed/reviews_final.RData", "01_data/reviews_final.RData"))
  if (is.na(input)) stop("Cannot find reviews_final.RData. Run cleaning first.")
  env <- new.env(parent = emptyenv())
  load(input, envir = env)
  if (!exists("reviews_final", env, inherits = FALSE)) stop("RData lacks reviews_final.")
  reviews <- env$reviews_final
  required_cols <- c("recommendationid", "review_clean", "review_api", "voted_up")
  if (!is.data.frame(reviews) || !nrow(reviews) || !all(required_cols %in% names(reviews)))
    stop("Cleaned data must contain: ", paste(required_cols, collapse = ", "))
  clean <- as.character(reviews$review_clean)
  if (anyNA(clean) || any(!nzchar(trimws(clean)))) stop("Empty dictionary text: check cleaning.")
  if (any(grepl("[^a-z ]", clean))) stop("review_clean should contain only lowercase ASCII letters and spaces.")
  tokens <- strsplit(trimws(clean), "[[:space:]]+")
  words_per_review <- lengths(tokens)

  processed <- file.path(root, "01_data", "processed")
  report_dir <- file.path(root, "03_report")
  if (!dir.exists(report_dir) && dir.exists(file.path(root, "report"))) report_dir <- file.path(root, "report")
  graph_dir <- file.path(report_dir, "graphs")
  dir.create(processed, recursive = TRUE, showWarnings = FALSE)
  dir.create(graph_dir, recursive = TRUE, showWarnings = FALSE)

  # Method 1: manual Bing scores, plus unadjusted counts for diagnosis.
  message("1/4 Manual Bing")
  manual_lex <- load_bing(root)
  m <- t(vapply(tokens, manual_bing_one, c(pos_raw = 0, neg_raw = 0, pos = 0, neg = 0, flipped = 0),
                positive = manual_lex$positive, negative = manual_lex$negative))
  m <- as.data.frame(m)
  result <- data.frame(
    sentiment_token_count = words_per_review,
    bing_pos_raw = m$pos_raw, bing_neg_raw = m$neg_raw,
    bing_pos = m$pos, bing_neg = m$neg, bing_negation_flips = m$flipped,
    bing_matched = m$pos + m$neg,
    bing_net_raw = m$pos_raw - m$neg_raw, bing_net = m$pos - m$neg)
  result$bing_score_unadjusted <- normalise_score(m$pos_raw, m$neg_raw)
  result$bing_score_exact <- normalise_score(m$pos, m$neg)
  result$bing_score <- round(result$bing_score_exact, 2) # required by Task 5
  result$bing_label <- polarity_label(m$pos, m$neg)
  result$bing_coverage_pct <- percentage(result$bing_matched, words_per_review)

  # sensitivity check: does the enhanced cleaning column alter the result?
  # It remains separate from the required analysis and never replaces review_clean.
  if ("review_sentiment" %in% names(reviews)) {
    enhanced <- as.character(reviews$review_sentiment)
    enhanced[is.na(enhanced)] <- ""
    if (all(!grepl("[^a-z ]", enhanced))) {
      enhanced_tokens <- strsplit(trimws(enhanced), "[[:space:]]+")
      em <- t(vapply(enhanced_tokens, manual_bing_one,
        c(pos_raw = 0, neg_raw = 0, pos = 0, neg = 0, flipped = 0),
        positive = manual_lex$positive, negative = manual_lex$negative))
      result$bing_enhanced_matched <- em[, "pos"] + em[, "neg"]
      result$bing_enhanced_score <- normalise_score(em[, "pos"], em[, "neg"])
      result$bing_enhanced_label <- polarity_label(em[, "pos"], em[, "neg"])
    }
  }

  # Method 2: package Bing. Check the actual implementation, not assumptions.
  message("2/4 Syuzhet Bing")
  pkg_lex <- syuzhet::get_sentiment_dictionary("bing")
  if (!all(c("word", "value") %in% names(pkg_lex)) ||
      !all(pkg_lex$value %in% c(-1, 1)))
    stop("Unexpected Syuzhet Bing dictionary format; inspect the installed version.")
  pkg_lex$word <- as.character(pkg_lex$word)
  raw_pkg <- as.numeric(syuzhet::get_sentiment(clean, method = "bing"))
  stopifnot(length(raw_pkg) == nrow(reviews))
  distinct <- package_bing_counts(tokens, pkg_lex, distinct = TRUE)
  occurrence <- package_bing_counts(tokens, pkg_lex, distinct = FALSE)
  matches_unique <- same_score(raw_pkg, distinct[, "pos"] - distinct[, "neg"])
  matches_occ <- same_score(raw_pkg, occurrence[, "pos"] - occurrence[, "neg"])
  # Prefer distinct when both fit equally; the published membership-based
  # implementation uses each dictionary entry once, not every token occurrence.
  use_distinct <- sum(matches_unique) >= sum(matches_occ)
  counts <- if (use_distinct) distinct else occurrence
  reconstructed <- counts[, "pos"] - counts[, "neg"]
  verified <- same_score(raw_pkg, reconstructed)
  result$syuzhet_raw <- raw_pkg
  result$syuzhet_pos <- counts[, "pos"]
  result$syuzhet_neg <- counts[, "neg"]
  result$syuzhet_reconstruction_ok <- verified
  result$syuzhet_matched <- result$syuzhet_pos + result$syuzhet_neg
  result$syuzhet_score <- normalise_score(result$syuzhet_pos, result$syuzhet_neg)
  result$syuzhet_score[!verified] <- NA_real_
  result$syuzhet_label <- polarity_label(result$syuzhet_pos, result$syuzhet_neg)
  result$syuzhet_label[!verified] <- "unavailable"
  # These two columns isolate the effects of repeat counting and dictionary version.
  result$syuzhet_reconstructed_distinct <- distinct[, "pos"] - distinct[, "neg"]
  result$syuzhet_reconstructed_occurrence <- occurrence[, "pos"] - occurrence[, "neg"]

  # Method 3: NRC. Emotional categories are overlapping; not exclusive labels.
  message("3/4 NRC sentiment and emotions (this can take a few minutes)")
  emotions <- c("anger", "anticipation", "disgust", "fear", "joy", "sadness", "surprise", "trust")
  nrc <- syuzhet::get_nrc_sentiment(clean, language = "english")
  stopifnot(nrow(nrc) == nrow(reviews), all(c(emotions, "positive", "negative") %in% names(nrc)))
  nrc <- nrc[, c("positive", "negative", emotions), drop = FALSE]
  stopifnot(all(vapply(nrc, function(x) is.numeric(x) && all(is.finite(x) & x >= 0), logical(1))))
  names(nrc) <- paste0("nrc_", names(nrc))
  result <- cbind(result, nrc)
  result$nrc_net <- result$nrc_positive - result$nrc_negative
  result$nrc_score <- normalise_score(result$nrc_positive, result$nrc_negative)
  result$nrc_label <- polarity_label(result$nrc_positive, result$nrc_negative)
  # A small probe documents the behaviour of the package version installed.
  probe_words <- c("good", "good good good", "not good", "bad", "not bad")
  probe_bing <- syuzhet::get_sentiment(probe_words, method = "bing")
  probe_nrc <- syuzhet::get_nrc_sentiment(probe_words, language = "english")

  # Method 4: send only lightly cleaned review text
  message("4/4 RoBERTa")
  api <- tryCatch(run_roberta(reviews$review_api, file.path(processed, "roberta_cache.rds")),
    error = function(e) {
      warning("RoBERTa could not run: ", conditionMessage(e), call. = FALSE)
      # Do not destroy an unreadable cache or guess missing predictions.
      list(data = data.frame(roberta_label = rep(NA_character_, nrow(reviews)),
                             roberta_confidence = rep(NA_real_, nrow(reviews)),
                             roberta_status = rep("unavailable", nrow(reviews))),
           cached_rows = NA_integer_, unique_needed = NA_integer_, new_unique = NA_integer_,
           messages = conditionMessage(e), cache_updated = "Unavailable")
    })
  result <- cbind(result, api$data)
  result$steam_label <- steam_label(reviews$voted_up)
  if (any(names(result) %in% names(reviews)))
    stop("Sentiment column names already exist in the cleaned input. Load the original cleaning output.")

  # Save  scores alongside the original metadata and text, in the same row order.
  reviews_sentiment <- cbind(reviews, result)
  stopifnot(nrow(reviews_sentiment) == nrow(reviews),
            identical(reviews_sentiment$recommendationid, reviews$recommendationid),
            all(is.na(result$bing_score) | abs(result$bing_score) <= 1),
            all(is.na(result$syuzhet_score) | abs(result$syuzhet_score) <= 1),
            all(is.na(result$nrc_score) | abs(result$nrc_score) <= 1),
            all(result$bing_matched == result$bing_pos_raw + result$bing_neg_raw))
  # Do not replace existing successful predictions with missing ones if the
  # if cache was moved/deleted. Restore the cache or enable RUN_ROBERTA first.
  previous_path <- file.path(processed, "reviews_sentiment.RData")
  if (file.exists(previous_path)) {
    previous <- new.env(parent = emptyenv())
    load(previous_path, envir = previous)
    if (exists("reviews_sentiment", previous, inherits = FALSE)) {
      old <- previous$reviews_sentiment
      if (all(c("recommendationid", "review_api", "roberta_status") %in% names(old))) {
        i <- match(as.character(reviews$recommendationid), as.character(old$recommendationid))
        same <- !is.na(i) & !is.na(old$review_api[i]) &
          as.character(reviews$review_api) == as.character(old$review_api[i])
        lost <- same & old$roberta_status[i] %in% "ok" & result$roberta_status != "ok"
        if (any(lost, na.rm = TRUE))
          stop("Existing RoBERTa predictions would be lost. Restore roberta_cache.rds or enable RUN_ROBERTA.")
      }
    }
  }
  save(reviews_sentiment, file = file.path(processed, "reviews_sentiment.RData"))
  write.csv(reviews_sentiment, file.path(processed, "reviews_sentiment.csv"),
            row.names = FALSE, fileEncoding = "UTF-8")

  # 7. Results, comparison and diagnostics 
  lines <- character()
  add <- function(...) lines <<- c(lines, paste0(...))
  show <- function(title, x) {
    add("\n", title)
    lines <<- c(lines, capture.output(print(x, row.names = FALSE, digits = 5)))
  }
  method_names <- c("Manual Bing", "Syuzhet Bing", "NRC", "RoBERTa")
  labels <- list("Manual Bing" = result$bing_label, "Syuzhet Bing" = result$syuzhet_label,
                 "NRC" = result$nrc_label,
                 "RoBERTa" = ifelse(is.na(result$roberta_label), "unavailable", result$roberta_label))
  classes <- c("positive", "neutral", "negative", "no_match", "unavailable")
  distributions <- do.call(rbind, lapply(method_names, function(method) {
    counts <- as.integer(table(factor(labels[[method]], levels = classes)))
    data.frame(method = method, label = classes, n = counts,
               percent = percentage(counts, nrow(reviews)))
  }))
  stopifnot(all(vapply(split(distributions$n, distributions$method), sum, numeric(1)) == nrow(reviews)))
  add("Input: ", input)
  add("Analysed reviews: ", nrow(reviews), " (all four methods retain the same rows)")
  add("Dictionary input: review_clean; RoBERTa input: review_api.")
  add("Unmatched dictionary reviews have NA scores and no_match labels, not neutral.")
  add("Scores and labels are separate; Manual Bing score is rounded for the course, labels use exact counts.")
  add("\nA. Manual Bing")
  add("Lexicon: ", manual_lex$source)
  add("Positive entries: ", length(manual_lex$positive), "; negative entries: ", length(manual_lex$negative),
      "; ambiguous entries excluded: ", length(manual_lex$overlap))
  add("Tokens matched: ", sum(result$bing_matched), " of ", sum(words_per_review),
      " (", round(percentage(sum(result$bing_matched), sum(words_per_review)), 2), "%).")
  add("Raw positive: ", sum(m$pos_raw), "; raw negative: ", sum(m$neg_raw),
      "; adjusted positive: ", sum(m$pos), "; adjusted negative: ", sum(m$neg))
  add("No polarity matches: ", sum(result$bing_matched == 0), "; mean review-level token coverage: ",
      round(safe_mean(result$bing_coverage_pct), 2), "%.")
  add("Negation flips: ", sum(m$flipped), "; reviews affected: ", sum(m$flipped > 0))
  add("Reviews whose polarity label changed after negation: ",
      sum(polarity_label(m$pos_raw, m$neg_raw) != result$bing_label))
  add("Rule: flip the sentiment of the next word only if it is a matched opinion word immediately preceded by not.")
  add("This is not a full negation-scope, sarcasm or contextual model; cleaning can change adjacency.")
  if ("bing_enhanced_score" %in% names(result)) {
    add("\nOptional sensitivity check: extra slang/emoji-aware cleaning, same Manual Bing rule.")
    show("Strict vs enhanced dictionary input (same reviews)", data.frame(
      input = c("review_clean", "review_sentiment"),
      matched_tokens = c(sum(result$bing_matched), sum(result$bing_enhanced_matched)),
      reviews_scored = c(sum(is.finite(result$bing_score_exact)), sum(is.finite(result$bing_enhanced_score))),
      mean_score = c(safe_mean(result$bing_score_exact), safe_mean(result$bing_enhanced_score))))
    add("Reviews with a changed label: ", sum(result$bing_label != result$bing_enhanced_label))
    add("Sensitivity results are not used in the four required method comparisons.")
  }

  add("\nB. Syuzhet Bing: opening the black box")
  add("Package version: ", as.character(packageVersion("syuzhet")))
  add("Raw scores matching distinct-word reconstruction: ", sum(matches_unique), "/", nrow(reviews))
  add("Raw scores matching occurrence reconstruction: ", sum(matches_occ), "/", nrow(reviews))
  add("Selected count convention: ", if (use_distinct) "distinct-word membership" else "token occurrences")
  add("Normalized package score calculated only where raw score reconstruction agrees: ", sum(verified))
  add("Raw package score equals unadjusted manual raw net: ", sum(same_score(raw_pkg, result$bing_net_raw)))
  add("Raw package score equals negation-adjusted manual raw net: ", sum(same_score(raw_pkg, result$bing_net)))
  add("Positive lexicon overlap: ", length(intersect(manual_lex$positive, pkg_lex$word[pkg_lex$value == 1])),
      "; negative overlap: ", length(intersect(manual_lex$negative, pkg_lex$word[pkg_lex$value == -1])))
  add("Manual-only positive / negative entries: ",
      length(setdiff(manual_lex$positive, pkg_lex$word[pkg_lex$value == 1])), " / ",
      length(setdiff(manual_lex$negative, pkg_lex$word[pkg_lex$value == -1])))
  add("Package-only positive / negative entries: ",
      length(setdiff(pkg_lex$word[pkg_lex$value == 1], manual_lex$positive)), " / ",
      length(setdiff(pkg_lex$word[pkg_lex$value == -1], manual_lex$negative)))
  add("Package raw scores are net sums; our normalized package scores divide by reconstructed positive + negative hits.")
  show("Installed-package test examples (repetition and negation)",
       cbind(data.frame(text = probe_words, syuzhet_bing = probe_bing), probe_nrc[, c("positive", "negative")]))
  add("Different scores can reflect repeat counting, dictionary differences, negation, and normalization.")
  add("The source implementation uses dictionary membership; the reconstruction and probes check the installed version.")

  add("\nC. NRC")
  add("NRC polarity score = (positive - negative)/(positive + negative). No custom negation correction.")
  add("A word may match multiple emotions and both polarity categories; counts need not add to a token total.")
  add("The package's counts are retained as returned; the preceding repeated-word probe documents its behavior.")
  emotion_table <- do.call(rbind, lapply(c("All reviews", "Recommended", "Not recommended"), function(g) {
    keep <- if (g == "All reviews") rep(TRUE, nrow(result)) else
      result$steam_label %in% (if (g == "Recommended") "positive" else "negative")
    do.call(rbind, lapply(emotions, function(e) {
      x <- result[[paste0("nrc_", e)]][keep]
      data.frame(group = g, emotion = e, reviews = sum(keep), total_hits = sum(x),
                 reviews_with_match = sum(x > 0), percent_with_match = percentage(sum(x > 0), length(x)),
                 mean_hits = safe_mean(x))
    }))
  }))
  show("NRC emotional profiles: totals and prevalence by recommendation", emotion_table)

  add("\nD. RoBERTa")
  add("Endpoint: ", API_URL, "; batch size: ", API_BATCH_SIZE,
      "; new calls enabled: ", RUN_ROBERTA)
  add("Maximum new unique texts requested in this run: ", API_MAX_NEW_TEXTS)
  add("Successful review predictions: ", sum(result$roberta_status == "ok"), "/", nrow(result))
  add("Previously cached review rows: ", api$cached_rows,
      "; uncached unique texts at start: ", api$unique_needed, "; new unique predictions: ", api$new_unique)
  add("Cache last updated: ", api$cache_updated)
  show("API status", as.data.frame(table(result$roberta_status)))
  if (length(api$messages)) for (msg in api$messages) add(msg)
  add("Confidence is the returned predicted-label probability/score, not sentiment magnitude.")
  if (any(result$roberta_status != "ok")) add("WARNING: RoBERTa is incomplete; rerun to resume. Missing predictions are not negative or neutral.")
  conf <- do.call(rbind, lapply(c("positive", "neutral", "negative"), function(g)
    score_summary(result$roberta_confidence[result$roberta_label %in% g], g)))
  show("RoBERTa confidence summaries by predicted label (not comparable to polarity scores)", conf)

  show("E1. Sentiment label distributions (all retained reviews included in denominator)", distributions)
  # Steam is the user's binary recommendation, not another NLP model.
  steam_counts <- as.integer(table(factor(ifelse(is.na(result$steam_label),
    "unavailable", result$steam_label), levels = classes)))
  steam_distribution <- data.frame(method = "Steam (reference)", label = classes,
    n = steam_counts, percent = percentage(steam_counts, nrow(reviews)))
  show("E1b. Steam recommendation distribution (all retained reviews)", steam_distribution)
  add("Steam voted_up is the reviewer's recommendation; it is not neutral sentiment or a model score.")
  scores <- list("Manual Bing" = result$bing_score_exact, "Syuzhet Bing" = result$syuzhet_score,
                 "NRC" = result$nrc_score)
  raw_scores <- list("Manual Bing before negation" = result$bing_net_raw,
                     "Manual Bing after negation" = result$bing_net,
                     "Syuzhet Bing raw" = result$syuzhet_raw, "NRC raw net" = result$nrc_net)
  show("E2a. Raw net scores (not necessarily on the same measurement scale)",
       do.call(rbind, lapply(names(raw_scores), function(k) score_summary(raw_scores[[k]], k))))
  show("E2b. Normalized dictionary score summaries (no matches excluded)", do.call(rbind,
    lapply(names(scores), function(k) score_summary(scores[[k]], k))))
  pairs <- combn(names(scores), 2, simplify = FALSE)
  correlation <- do.call(rbind, lapply(pairs, function(pair) {
    x <- scores[[pair[1]]]; y <- scores[[pair[2]]]
    ok <- is.finite(x) & is.finite(y)
    valid <- sum(ok) > 1 && length(unique(x[ok])) > 1 && length(unique(y[ok])) > 1
    data.frame(method1 = pair[1], method2 = pair[2], comparable_n = sum(ok),
      pearson = if (valid) cor(x[ok], y[ok]) else NA_real_,
      spearman = if (valid) cor(x[ok], y[ok], method = "spearman") else NA_real_)
  }))
  show("E3. Pairwise score correlations (complete scored pairs only)", correlation)
  agree <- do.call(rbind, lapply(combn(method_names, 2, simplify = FALSE), function(pair) {
    a <- labels[[pair[1]]]; b <- labels[[pair[2]]]
    ok <- a %in% classes[1:3] & b %in% classes[1:3]
    data.frame(method1 = pair[1], method2 = pair[2], comparable_n = sum(ok),
               label_agreement_pct = percentage(sum(a[ok] == b[ok]), sum(ok)))
  }))
  show("E4. Pairwise label agreement (positive, neutral, negative; no_match/unavailable omitted)", agree)

  # voted_up is an imperfect recommendation proxy, not annotated sentiment truth.
  metrics <- do.call(rbind, lapply(method_names, function(k)
    binary_metrics(labels[[k]], result$steam_label, k)))
  show("F1. Agreement with Steam recommendations (binary predictions only)", metrics)
  add("Coverage is the share of known recommendations receiving a positive/negative prediction.")
  add("Agreement, precision, recall and F1 are conditional on that binary subset. Compare coverage as well.")
  add("Balanced agreement averages positive and negative recall; the majority baseline uses the same binary subset.")
  add("High agreement can be misleading in an imbalanced recommendation sample.")
  show("F2. Full recommendation-by-prediction counts (including neutral/no_match/unavailable)",
       do.call(rbind, lapply(method_names, function(k) {
         tab <- as.data.frame(table(
           steam = factor(result$steam_label, levels = c("positive", "negative")),
           prediction = factor(labels[[k]], levels = classes)))
         cbind(method = k, tab)
       })))
  comparable_methods <- method_names[vapply(labels, function(x) any(x %in% c("positive", "negative")), logical(1))]
  common <- !is.na(result$steam_label)
  for (k in comparable_methods) common <- common & labels[[k]] %in% c("positive", "negative")
  if (length(comparable_methods)) show("F3. Fair comparison on the same binary-prediction subset",
    data.frame(method = comparable_methods, common_n = sum(common),
      agreement_pct = vapply(comparable_methods, function(k)
        percentage(sum(labels[[k]][common] == result$steam_label[common]), sum(common)), numeric(1))))
  add("The common subset is selective, particularly when dictionaries lack matching words.")

  # Illustrative real examples of disagreement; inspect in context before drawing conclusions.
  different <- which(is.finite(result$bing_score_exact) & is.finite(result$syuzhet_score) &
                       abs(result$bing_score_exact - result$syuzhet_score) > 1e-8)
  different <- head(different[order(-abs(result$bing_score_exact[different] -
                                         result$syuzhet_score[different]))], 8)
  if (length(different)) show("G1. Largest normalized Manual vs Syuzhet differences (examples)",
    data.frame(id = reviews$recommendationid[different],
      clean_excerpt = substr(clean[different], 1, 130),
      manual = result$bing_score[different], package = round(result$syuzhet_score[different], 3),
      negation_flips = result$bing_negation_flips[different]))
  api_diff <- which(result$bing_label %in% classes[1:3] & result$roberta_label %in% classes[1:3] &
                      result$bing_label != result$roberta_label)
  api_diff <- head(api_diff[order(-result$roberta_confidence[api_diff])], 8)
  if (length(api_diff)) show("G2. Manual vs RoBERTa disagreements (highest model confidence first)",
    data.frame(id = reviews$recommendationid[api_diff],
      excerpt = substr(gsub("[\r\n]+", " ", reviews$review_api[api_diff]), 1, 160),
      manual = result$bing_label[api_diff], roberta = result$roberta_label[api_diff],
      confidence = round(result$roberta_confidence[api_diff], 3)))
  add("These examples are diagnostic, not a random sample or verified errors.")

  # 8. Visualizations 
  # Reuse the EDA color convention and save all plots at 300 dpi.
  palette <- c(positive = "#247866", neutral = "#8B939D", negative = "#B84D56",
               no_match = "#D6B56E", unavailable = "#CCD0D4")
  theme_sentiment <- theme_minimal(base_size = 12) +
    theme(plot.title = element_text(face = "bold", colour = "#23364A"),
          plot.subtitle = element_text(colour = "#52677A"),
          plot.caption = element_text(colour = "#52677A", hjust = 0, size = 9),
          legend.position = "bottom", legend.title = element_blank(),
          panel.grid.minor = element_blank(), plot.margin = margin(12, 14, 12, 12))
  figures <- character()
  save_plot <- function(name, plot, width = 8, height = 5) {
    file <- paste0("task5_", name, ".png")
    ggsave(file.path(graph_dir, file), plot + theme_sentiment,
           width = width, height = height, dpi = 300, units = "in", bg = "white")
    figures <<- c(figures, file)
  }

  # Figure 1: the only comparable Steam value is its binary recommendation.
  plot_distribution <- rbind(distributions, steam_distribution)
  plot_distribution$method <- factor(plot_distribution$method,
    levels = c(method_names, "Steam (reference)"))
  plot_distribution$label <- factor(plot_distribution$label, levels = classes)
  save_plot("01_label_distribution", ggplot(plot_distribution,
    aes(method, percent, fill = label)) +
    geom_col(width = .72) +
    geom_text(aes(label = ifelse(percent >= 6, paste0(round(percent, 1), "%"), ""),
                  colour = label), position = position_stack(vjust = .5), size = 3.2) +
    scale_colour_manual(values = c(positive = "white", neutral = "#182B37", negative = "white",
      no_match = "#182B37", unavailable = "#182B37"), guide = "none") +
    coord_flip() + scale_fill_manual(values = palette, drop = FALSE,
      labels = c(positive = "Positive", neutral = "Neutral", negative = "Negative",
                 no_match = "No match", unavailable = "Unavailable")) +
    scale_y_continuous(breaks = seq(0, 100, 25), labels = function(x) paste0(x, "%")) +
    labs(title = "Sentiment methods and Steam recommendations",
      subtitle = "All retained reviews; Steam is a binary human recommendation",
      x = NULL, y = "Share of all reviews"), 9, 5.2)

  # Figure 2: compare score distributions WITHIN each Steam group.
  # Each histogram uses its own scored-review denominator, not the dataset total.
  steam_group <- ifelse(result$steam_label %in% "positive", "Recommended",
                   ifelse(result$steam_label %in% "negative", "Not recommended", "Unknown"))
  steam_colors <- c("Recommended" = "#247866", "Not recommended" = "#B84D56", "Unknown" = "#8B939D")
  long_scores <- do.call(rbind, lapply(names(scores), function(k)
    data.frame(method = k, score = scores[[k]], steam = steam_group)))
  long_scores <- long_scores[is.finite(long_scores$score), , drop = FALSE]
  if (nrow(long_scores)) {
    group_scores <- split(long_scores, list(long_scores$method, long_scores$steam), drop = TRUE)
    score_bins <- do.call(rbind, lapply(group_scores, function(g) {
      breaks <- seq(-1, 1, .1)
      bin <- cut(g$score, breaks = breaks, include.lowest = TRUE)
      data.frame(method = g$method[1], steam = g$steam[1],
        midpoint = head(breaks, -1) + .05,
        percent = 100 * as.numeric(table(bin)) / nrow(g))
    }))
    score_bins$method <- factor(score_bins$method, levels = names(scores))
    score_bins$steam <- factor(score_bins$steam, levels = names(steam_colors))
    save_plot("02_dictionary_scores", ggplot(score_bins, aes(midpoint, percent, fill = steam)) +
      geom_col(width = .095) + facet_grid(method ~ steam) +
      scale_fill_manual(values = steam_colors) + guides(fill = "none") +
      scale_x_continuous(breaks = seq(-1, 1, .5)) +
      scale_y_continuous(labels = function(x) paste0(x, "%")) +
      labs(title = "Normalized dictionary scores by Steam recommendation",
           subtitle = "Percentage within each method and recommendation group; matched reviews only",
           x = "Polarity (-1 to +1)", y = "Share of scored reviews"), 10, 7)
  }

  scatter <- data.frame(manual = result$bing_score_exact, syuzhet = result$syuzhet_score,
                        steam = steam_group)
  scatter <- scatter[is.finite(scatter$manual) & is.finite(scatter$syuzhet), ]
  if (nrow(scatter)) save_plot("03_bing_comparison", ggplot(scatter, aes(manual, syuzhet)) +
    geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "#71869A") +
    geom_count(aes(colour = steam), alpha = .5) + facet_wrap(~steam) +
    scale_colour_manual(values = steam_colors) + guides(colour = "none") +
    coord_fixed(xlim = c(-1, 1), ylim = c(-1, 1)) +
    labs(title = "Manual Bing versus Syuzhet Bing by Steam recommendation",
         subtitle = "Points on the diagonal have equal scores; point size is the number of reviews",
         x = "Manual (negation adjusted)", y = "Syuzhet (normalized)", size = "Reviews"), 10, 5.5)

  ep <- emotion_table[emotion_table$group != "All reviews" & is.finite(emotion_table$percent_with_match), ]
  if (nrow(ep)) save_plot("04_nrc_emotions", ggplot(ep, aes(emotion, percent_with_match, fill = group)) +
    geom_col(position = position_dodge(.8), width = .72) + coord_flip() +
    scale_fill_manual(values = c("Recommended" = "#247866", "Not recommended" = "#B84D56")) +
    scale_y_continuous(labels = function(x) paste0(x, "%"), limits = c(0, 100)) +
    labs(title = "NRC emotions by Steam recommendation",
         subtitle = "Percentage of reviews with at least one match for each emotion",
         x = NULL, y = "Share of reviews", caption = "A review can match multiple emotions."), 8, 5.7)

  # Overall NRC profile: all eight emotions, including joy and anger.
  overall <- emotion_table[emotion_table$group == "All reviews", ]
  save_plot("07_nrc_overall", ggplot(overall, aes(reorder(emotion, percent_with_match),
      percent_with_match)) +
    geom_col(fill = "#647AAB", width = .72) +
    geom_text(aes(label = paste0(round(percent_with_match, 1), "%")), hjust = -.15, size = 3.5) +
    coord_flip() + scale_y_continuous(limits = c(0, 110), breaks = seq(0, 100, 25),
      labels = function(x) paste0(x, "%")) +
    labs(title = "NRC emotional profile across all reviews",
      subtitle = "Share with at least one match for each emotion",
      x = NULL, y = "Share of reviews",
      caption = "Emotions overlap and therefore need not add to 100%."), 8, 5.7)

  metric_plot <- rbind(
    data.frame(method = metrics$method, metric = "Binary coverage", percent = metrics$coverage_pct),
    data.frame(method = metrics$method, metric = "Agreement", percent = metrics$agreement_pct),
    data.frame(method = metrics$method, metric = "Majority baseline", percent = metrics$majority_baseline_pct),
    data.frame(method = metrics$method, metric = "Balanced agreement", percent = metrics$balanced_agreement_pct))
  metric_plot <- metric_plot[is.finite(metric_plot$percent), ]
  metric_plot$metric <- factor(metric_plot$metric,
    levels = c("Binary coverage", "Agreement", "Majority baseline", "Balanced agreement"))
  if (nrow(metric_plot)) save_plot("05_steam_agreement", ggplot(metric_plot, aes(method, percent, fill = metric)) +
    geom_col(width = .72) + facet_wrap(~metric, ncol = 2) +
    geom_text(aes(label = paste0(round(percent, 1), "%")), vjust = -.3, size = 3) +
    scale_fill_manual(values = c("Binary coverage" = "#8B9EB0", "Agreement" = "#247866",
      "Majority baseline" = "#D6B56E", "Balanced agreement" = "#647AAB")) + guides(fill = "none") +
    scale_y_continuous(limits = c(0, 112), breaks = seq(0, 100, 25),
                       labels = function(x) paste0(x, "%")) +
    labs(title = "Sentiment agreement with Steam recommendations",
         subtitle = "Coverage uses all known recommendations; other metrics use binary predictions",
         x = NULL, y = "Percentage", caption = "Steam recommendations are a proxy, not annotated sentiment truth."), 11, 6.7)

  confidence <- result[is.finite(result$roberta_confidence), ]
  if (nrow(confidence)) save_plot("06_roberta_confidence", ggplot(confidence, aes(roberta_confidence, fill = roberta_label)) +
    geom_histogram(binwidth = .05, boundary = 0, colour = "white", show.legend = FALSE) +
    facet_wrap(~roberta_label, ncol = 1) + scale_fill_manual(values = palette) +
    scale_x_continuous(breaks = seq(0, 1, .2)) +
    labs(title = "RoBERTa prediction confidence", subtitle = "Successful predictions only, grouped by predicted label",
         x = "Returned confidence (not polarity intensity)", y = "Reviews"), 8, 6)

  # Steam is used to assess agreement, never as a confidence score.
  compare_conf <- confidence[confidence$roberta_label %in% c("positive", "negative") &
    confidence$steam_label %in% c("positive", "negative"), ]
  if (nrow(compare_conf)) {
    compare_conf$agreement <- ifelse(compare_conf$roberta_label == compare_conf$steam_label,
      "Agrees with Steam", "Disagrees with Steam")
    save_plot("08_roberta_confidence_agreement", ggplot(compare_conf,
      aes(agreement, roberta_confidence, fill = agreement)) +
      geom_boxplot(width = .55, outlier.alpha = .25) +
      facet_wrap(~roberta_label) +
      scale_fill_manual(values = c("Agrees with Steam" = "#247866", "Disagrees with Steam" = "#B84D56")) +
      scale_y_continuous(limits = c(0, 1)) + guides(fill = "none") +
      labs(title = "RoBERTa confidence and Steam agreement",
        subtitle = "Known Steam recommendation and binary model predictions only",
        x = NULL, y = "Model confidence",
        caption = "Confidence and agreement are not proof that the sentiment label is correct."), 10, 5.3)
  }

  add("\nH. Generated figures")
  for (f in figures) add("graphs/", f)
  add("\nI. Limitations and next steps")
  add("Dictionary methods miss context, negation scope, sarcasm, game-specific vocabulary and sometimes emojis.")
  add("RoBERTa is trained/fine-tuned on a different domain (tweets); Steam review performance is not guaranteed.")
  add("No text was manually shortened for the API; server-side truncation is unknown.")
  add("Do not treat model confidence as a continuous sentiment score or as proof of correctness.")
  add("Do not interpret comparisons with voted_up as validated accuracy against human sentiment annotations.")
  add("Alternative approaches include AFINN, VADER, domain-specific lexicons and classifiers trained on annotated gaming reviews.")
  add("For further comparisons, run 05_sentiment_diagnostics.R on the saved results.")
  add("Method references: Bing Liu opinion lexicon; tidytext::get_sentiments; syuzhet package and NRC (Mohammad & Turney); university sentiment API.")
  add("Documentation: https://juliasilge.github.io/tidytext/reference/get_sentiments.html")
  add("Syuzhet source: https://rdrr.io/cran/syuzhet/src/R/syuzhet.R")
  add("R version: ", R.version.string)
  add("syuzhet: ", as.character(packageVersion("syuzhet")), "; ggplot2: ", as.character(packageVersion("ggplot2")))
  write_sentiment_report(file.path(report_dir, "reports.txt"), lines)

  # Remove only stale figures owned by this script, e.g. confidence plot after an
  # API-disabled run with no cache. Never touch EDA or other report figures.
  expected <- paste0("task5_", c("01_label_distribution", "02_dictionary_scores", "03_bing_comparison",
    "04_nrc_emotions", "05_steam_agreement", "06_roberta_confidence",
    "07_nrc_overall", "08_roberta_confidence_agreement"), ".png")
  unlink(file.path(graph_dir, setdiff(expected, figures)))
  print(distributions, row.names = FALSE)
  print(metrics, row.names = FALSE)
  cat("\nSaved reviews_sentiment.RData and .csv, reports.txt, and ", length(figures),
      " Task 5 figures.\n", sep = "")
  if (any(result$roberta_status != "ok"))
    cat("RoBERTa is not complete. Check the API section of the report and rerun to resume.\n")
  invisible(list(data = reviews_sentiment, distributions = distributions, agreement = metrics,
                 emotion_profiles = emotion_table, correlations = correlation, pairwise_agreement = agree))
}

# Set SENTIMENT_FUNCTIONS_ONLY <- TRUE before sourcing to inspect/test helpers.
if (!isTRUE(if (exists("SENTIMENT_FUNCTIONS_ONLY", inherits = TRUE)) SENTIMENT_FUNCTIONS_ONLY else FALSE))
  sentiment_result <- run_sentiment_analysis()
