# Test the cleaning functions without loading the collected reviews.
# From the project root: testthat::test_file("02_code/test_clean_data.R")
library(testthat)

script <- c("clean_data.R", "02_code/clean_data.R",
            "R/clean_data.R", "02_code/R/clean_data.R")
script <- script[file.exists(script)][1]
if (is.na(script)) stop("clean_data.R not found. Working directory: ", getwd())

workspace <- new.env(parent = globalenv())
workspace$FUNCTIONS_ONLY <- TRUE
script <- normalizePath(script, mustWork = TRUE)
workspace$script <- script
base::source(script, local = workspace, encoding = "UTF-8")
stopifnot(identical(workspace$RUN_PIPELINE, FALSE))

# Evaluate tests in the same workspace as the cleaning functions. Do not copy
# their definitions into the calling environment or use old global variables.
evalq({

has <- function(text, words) {
  out <- strsplit(clean_review(text), " ")[[1]]
  all(words %in% out)
}

# Existing tests from the project ------------------------------------------------
test_that("negation: n't and cannot", {
  expect_equal(clean_review("I don't like it"), "not like")
  expect_equal(clean_review("I cannot recommend it"), "not recommend")
  expect_equal(clean_review("I won\u2019t recommend it"), "not recommend")
  expect_equal(clean_review("I dont like it"), "not like")
  expect_true(has("It wouldn't've worked", c("not", "worked")))
})

test_that("negation: other negative words survive", {
  expect_equal(clean_review("Never good"), "never good")
  expect_equal(clean_review("No fun"), "no fun")
  expect_equal(clean_review("Without problems"), "without problems")
  expect_equal(clean_review("Nothing good"), "nothing good")
  expect_equal(clean_review("Barely playable"), "barely playable")
  expect_true(has("Not only good but amazing", c("not", "only", "but", "amazing")))
})

test_that("contractions", {
  expect_match(normalise_text("I'm sure we're here and they've left"),
               "i am sure we are here and they have left")
  expect_match(normalise_text("I'll go, let's play"), "i will go, let us play")
})

test_that("unicode and accents", {
  expect_equal(clean_review("caf\u00e9 na\u00efve"), "cafe naive")
  expect_equal(clean_review("\uff27\uff2f\uff2f\uff24"), "good")
  expect_equal(clean_review("good\U0001F525bad"), "good bad")
  expect_equal(light_clean("fun &amp; hard"), "fun & hard")
  expect_equal(light_clean("go\u200bod\u00a0game"), "good game")
  expect_equal(clean_review(NA_character_), "")
})

test_that("formatting and links", {
  expect_equal(light_clean("[b]Amazing[/b] [url=https://x.com]guide[/url]"), "Amazing guide")
  expect_equal(light_clean("[The graphics are amazing]"), "[The graphics are amazing]")
  expect_equal(light_clean("<b>Great</b><!-- hidden -->"), "Great")
  expect_equal(light_clean("good https://example.com a@b.com @player1"), "good")
  expect_equal(light_clean("\u2610 Bad\n\u2611 Good"), "Good")
})

test_that("emojis and emoticons", {
  expect_equal(clean_review("\U0001F621"), "angry")
  expect_equal(clean_review("fun :)"), "fun happy")
  expect_equal(clean_review("servers :("), "servers sad")
  f <- extract_features("\U0001F60D\U0001F60D\U0001F621 :D")
  expect_equal(f$emoji_count, 3)
  expect_equal(f$emoji_positive_count, 2)
  expect_equal(f$positive_emoticon_count, 1)
  expect_equal(extract_features("\U0001F44D\U0001F3FD")$emoji_count, 1)
})

test_that("repeated letters do not damage real words", {
  expect_equal(clean_review("sooooo goooooood"), "so good")
  expect_equal(clean_review("looooove booooring stoooop"), "love boring stop")
  expect_equal(clean_review("good cool book free still better"),
               "good cool book free still better")
  expect_equal(clean_review("GGG made an AAA game"), "ggg made aaa game")
})

test_that("gaming slang, profanity, spelling and hashtags", {
  expect_match(normalise_text("P2W and F2P"), "pay to win and free to play")
  expect_match(normalise_text("gr8 amazng PoE2"), "great amazing path of exile two")
  expect_equal(clean_review("f*** sh*t"), "fuck shit")
  expect_equal(extract_features("this \u2665\u2665\u2665\u2665 game")$profanity_count, 1)
  expect_equal(extract_features("this \u2665\u2665\u2665\u2665 game")$emoji_count, 0)
  expect_match(normalise_text("#PayToWin"), "pay to win")
  expect_match(normalise_text("pay-to-win, un-playable"), "pay to win, unplayable")
})

test_that("ratings, numbers, capitals and punctuation", {
  expect_equal(extract_features("10/10")$rating_normalized, 1)
  expect_equal(extract_features("4 out of 5")$rating_normalized, 0.8)
  expect_false(extract_features("24/7 on 12/10/2026, version 3.25")$contains_rating)
  expect_equal(clean_review("1000 hours, 60 FPS"), "hours fps")
  f <- extract_features("I HATE this!!! Why???")
  expect_equal(f$uppercase_word_count, 1)
  expect_equal(f$exclamation_count, 3)
  expect_equal(f$question_mark_count, 3)
})

test_that("spam and language flags", {
  expect_true(extract_features("use my referral code")$spam_flag)
  expect_true(extract_features(strrep("good ", 50))$spam_flag)
  expect_false(extract_features("Good game")$spam_flag)
  expect_true(extract_features("\u043e\u0447\u0435\u043d\u044c \u0445\u043e\u0440\u043e\u0448\u043e")$language_flag)
  expect_true(extract_features("!!!!!")$punctuation_only_flag)
})

test_that("dictionary text: not is kept, other stopwords are deleted", {
  expect_equal(clean_dictionary_review("I don't like it"), "not like")
  expect_equal(clean_dictionary_review("I DON\u2019T like it"), "not like")
  expect_equal(clean_dictionary_review("I dont like it"), "not like")
  # Expansion keeps the auxiliary; the final stopword list decides whether
  # it survives. Do not exempt can or will, which Task 3 does not require.
  expect_match(course_regex_clean("I cannot recommend it")$text, "can not recommend")
  expect_match(course_regex_clean("I won't want it")$text, "will not want")
  expect_equal(clean_dictionary_review("I cannot recommend it"),
               course_remove_stopwords("can not recommend"))
  expect_equal(clean_dictionary_review("I won't want it"),
               course_remove_stopwords("will not want"))
  expect_setequal(course_stopwords, setdiff(tm::stopwords("english"), "not"))
  expect_false("not" %in% course_stopwords)
  expect_equal(clean_dictionary_review("This is very good"), "good")
})

test_that("dictionary text: non-ASCII, links, numbers and punctuation go", {
  expect_equal(course_regex_clean("Caf\u00e9")$text, "Caf")
  expect_equal(clean_dictionary_review("\u043e\u0447\u0435\u043d\u044c"), "")
  expect_equal(clean_dictionary_review("great https://x.com 100 !!!"), "great")
  expect_equal(course_regex_clean("anti-cheat.Love")$text, "anti cheat Love")
  expect_equal(clean_dictionary_review("a"), "")
})

test_that("dictionary text: repeated letters, spelling, lower case", {
  expect_equal(clean_dictionary_review("goooooood"), "good")
  expect_equal(clean_dictionary_review("Good qwzrt GAME"), "good game")
})

test_that("dictionary text: rating is saved before numbers are deleted", {
  expect_equal(extract_rating("10/10"), 10)
  expect_equal(extract_rating("I give it 8.6/10!"), 8.6)
  expect_true(is.na(extract_rating("no rating, played on 12/10/2026")))
})

test_that("spell checking sees original capitalization before lowercasing", {
  words <- c("American", "american", "Good", "qwzrt")
  expected <- words[hunspell::hunspell_check(words, dict = english_dict)]
  actual <- course_spell_check(paste(words, collapse = " "), protect_gaming = FALSE)
  expect_equal(actual$text, paste(expected, collapse = " "))
  expect_setequal(actual$unknown, setdiff(words, expected))
  expect_equal(course_regex_clean("American GOOD")$text, "American GOOD")
  expect_equal(finish_course("American GOOD"), "american good")
})

test_that("extra features from the planning list", {
  f <- extract_features("NEVER again?! sooooo bad")
  expect_true(f$contains_negation)
  expect_true(f$contains_all_caps)
  expect_true(f$contains_elongation)
  expect_equal(f$max_letter_repetition, 5)
  expect_equal(f$interrobang_count, 1)
  expect_false(f$contains_profanity)
  expect_true(extract_features("don\u00e2\u20ac\u2122t")$encoding_flag)
  expect_false(extract_features("Caf\u00e9 is good")$encoding_flag)
})

# Regression tests for bugs in the old script -----------------------------------
test_that("the words in the spell-check report survive in the course column", {
  terms <- c("arpg", "poe", "diablo", "gg", "ggg", "gameplay", "arpgs", "devs",
             "rpg", "ok", "wasd", "lol", "laggy", "nerfed", "endgame", "wraeclast")
  # Test individual vocabulary membership as well as a combined review.
  expect_true(all(terms %in% gaming_words))
  actual <- strsplit(clean_dictionary_review(paste(toupper(terms), collapse = " "),
                                    protect_gaming = TRUE), " ")[[1]]
  expect_true(all(setdiff(terms, course_stopwords) %in% actual))
  aliases <- clean_dictionary_review("PoE2 P2W F2P", protect_gaming = TRUE)
  expect_false(grepl("[0-9]", aliases))
  expect_true(all(c("poe", "pay", "win", "free", "play") %in% strsplit(aliases, " ")[[1]]))
  expect_equal(clean_dictionary_review("GGG gameplay", protect_gaming = TRUE), "ggg gameplay")
  spell <- course_spell_check(c("PoE gameplay qwzrt", "WASD"), protect_gaming = TRUE)
  expect_true("qwzrt" %in% spell$unknown)
  expect_false(any(tolower(spell$removed) %in% terms))
  expect_equal(course_spell_check("qwzrt", protect_gaming = FALSE)$text, "")
  report <- spell_report(spell)
  expect_true(report$actually_removed[report$word == "qwzrt"] > 0)
  expect_equal(sum(report$hunspell_rejected),
               sum(report$gaming_rescued + report$actually_removed))
})

test_that("cleaning is vectorized and handles missing or blank text", {
  expect_equal(clean_review(c(NA_character_, "", "good")), c("", "", "good"))
  expect_equal(clean_dictionary_review(c(NA_character_, "", "good")), c("", "", "good"))
  expect_equal(clean_dictionary_review(character()), character())
  expect_equal(light_clean(c(NA_character_, "", "Great!")), c("", "", "Great!"))
})

test_that("emoji clusters, numbers and HTML entities do not merge words", {
  expect_equal(extract_features("\U0001F44D\U0001F3FD\U0001F44D")$emoji_count, 2)
  expect_equal(extract_features("\U0001F469\u200d\U0001F4BB")$emoji_count, 1)
  expect_equal(light_clean("good &#38; fun"), "good & fun")
  expect_equal(light_clean("don&#x2019;t"), "don't")
  expect_equal(clean_review("good/bad"), "good bad")
  expect_equal(clean_review("good42bad"), "good bad")
  expect_equal(clean_review("good\U0001F525bad"), "good bad")
  expect_equal(course_regex_clean("good\U0001F525bad")$text, "good bad")
  expect_true(is.na(extract_rating("50/10")))
  expect_equal(extract_rating("50/10 actually 8/10"), 8)
  expect_true(is.na(extract_rating("https://example.com/8/10")))
  expect_true(is.na(extract_rating("9/10/2026")))
  expect_false(extract_features("I give it 20/10")$contains_rating)
})

test_that("URLs, formatting, profanity and edge cases are separated", {
  expect_equal(light_clean("a<script>alert(1)</script>b"), "a b")
  expect_equal(light_clean("[quote=player name]good[/quote]"), "good")
  expect_equal(light_clean("https://example.com"), "")
  expect_equal(clean_review("f****ing good"), "fucking good")
  expect_true(has("I barely like it but still play", c("barely", "but", "still")))
  expect_equal(light_clean("I love the game! :)"), "I love the game! :)")
  expect_equal(clean_review("sooooo coooool"), "so cool")
  expect_equal(course_spell_check(c("", " "))$text, c("", ""))
})

test_that("audits count the intended corpus only", {
  reset_audit(2L)
  x <- normalise_text(c("I don't like it", "I won't recommend it"))
  dictionary_clean(x)
  a <- audit_table(2L)
  expect_true(all(a$reviews_affected <= 2L))
  expect_equal(a$reviews_affected[a$operation == "Contraction expansion"], 2)
  reset_audit()
  clean_review("I don't like it")
  expect_equal(nrow(audit_table(2L)), 0L)
})

test_that("one common sample, source mapping, and excluded rows", {
  fixture <- data.frame(
    recommendationid = c("1", "1", "2", "3", "4", "5", NA, "6", "7", "8"),
    review = c("", "Good game", "\U0001F60D", "10/10", "Great game", "Great game",
               "Good", "https://example.com", "use my referral code", "!!!"),
    author_playtime_forever = c(60, 120, 45, 70, 60, 80, 90, 45, -1, 50),
    author_playtime_at_review = c(10, 60, 30, 70, 50, 20, 70, 40, 10, 20),
    timestamp_created = rep(1730000000, 10),
    timestamp_updated = rep(1730000100, 10),
    votes_up = c(rep(0, 9), -1), stringsAsFactors = FALSE)
  result <- prepare_reviews(fixture, protect_gaming = TRUE)
  final <- result$final
  expect_identical(final$review, fixture$review[final$source_row])
  expect_equal(result$exclusions$reason[result$exclusions$source_row == 1], "duplicate ID")
  expect_false(any(c(1, 3, 4, 8, 10) %in% final$source_row))
  expect_true(all(c(2, 5, 6, 7, 9) %in% final$source_row))
  expect_true(all(nzchar(final$review_api)))
  expect_true(all(nzchar(final$review_clean)))
  expect_equal(length(final$review_api), length(final$review_clean))
  expect_true(final$missing_id_flag[final$source_row == 7])
  expect_true(final$spam_flag[final$source_row == 9])
  expect_true(final$invalid_playtime_flag[final$source_row == 9])
  expect_equal(result$quality$n[result$quality$check == "invalid_votes_flag"], 1)
  expect_equal(final$playtime_total_hr[final$source_row == 2], 2)
  expect_true(is.na(final$playtime_total_hr[final$source_row == 9]))
  expect_equal(sum(result$attrition$n[-1]), nrow(fixture))
  expect_equal(nrow(final) + nrow(result$exclusions), nrow(fixture))
  expect_false(any(c("review_stemmed", "review_lemmatized", "review_normalized",
                     "review_raw") %in% names(final)))
  expect_false(any(c("all", "transformer", "sentiment", "common", "flagged") %in% names(result)))
  expect_error(prepare_reviews(fixture[FALSE, ]), "No review rows")
  expect_error(prepare_reviews(data.frame(review = "good")), "Missing required columns")
})

test_that("missing optional metadata and timestamp types are safe", {
  x <- data.frame(recommendationid = "99", review = "Good game")
  out <- prepare_reviews(x)
  expect_equal(nrow(out$final), 1)
  expect_true(is.na(out$final$playtime_total_hr))
  expect_false(out$final$invalid_playtime_flag)
  expect_equal(as.numeric(utc_timestamp("1970-01-02T00:00:00Z")), 86400)
  expect_equal(as.numeric(utc_timestamp(86400)), 86400)
})


test_that("team emoji meanings override generic labels", {
  expect_equal(emoji_category("\u2665"), "unknown")
  expect_equal(emoji_category("\u2665\ufe0f"), "love")
  expect_equal(emoji_category("\u2661"), "love")
  expect_equal(emoji_category("\U0001F44D\U0001F3FF"), "like")
  expect_equal(emoji_category("\U0001F44D\U0001F3FD"), "like")
  expect_equal(emoji_category("\U0001F525"), "fire")
  expect_equal(emoji_category("\U0001F4D8"), "unknown")
  f <- extract_features("\u2605 \u2661 \U0001F44D \U0001F44E \U0001F525 \u2705 \u274c")
  expect_equal(f$emoji_count, 7)
  expect_equal(f$emoji_positive_count, 2)
  expect_equal(f$emoji_negative_count, 1)
  expect_equal(f$emoji_unknown_count, 1)
  expect_equal(f$emoji_fire_count, 1)
  expect_equal(f$emoji_right_count, 1)
  expect_equal(f$emoji_false_count, 1)
  expect_equal(clean_review("good \U0001F525"), "good")
  expect_equal(light_clean("GREAT!!! \U0001F60D \U0001F525"), "GREAT!!! \U0001F60D \U0001F525")
  inventory <- emoji_report(c("Good \U0001F60D", "\U0001F60D", "\u2605"), c(TRUE, FALSE, TRUE))
  expect_equal(sum(inventory$initial_count), 3L)
  expect_equal(sum(inventory$retained_count), 2L)
  expect_equal(sum(inventory$excluded_count), 1L)
})

test_that("export uses processed data and one report", {
  root <- tempfile("review_project_")
  dir.create(file.path(root, "01_data", "raw"), recursive = TRUE)
  dir.create(file.path(root, "report"))
  gamereviews <- data.frame(recommendationid = c("012345678901234567", "2"),
                            review = c("GOOD game! \U0001F60D", "Bad game."),
                            stringsAsFactors = FALSE)
  save(gamereviews, file = file.path(root, "01_data", "raw", "gamereviews.RData"))
  run_cleaning(root)
  rdata <- file.path(root, "01_data", "processed", "reviews_final.RData")
  csv <- file.path(root, "01_data", "processed", "reviews_final.csv")
  report <- file.path(root, "report", "reports.txt")
  expect_true(all(file.exists(c(rdata, csv, report))))
  saved <- new.env()
  load(rdata, envir = saved)
  csv_data <- read.csv(csv, colClasses = "character", fileEncoding = "UTF-8",
                       check.names = FALSE)
  expect_equal(names(csv_data), names(saved$reviews_final))
  expect_equal(nrow(csv_data), nrow(saved$reviews_final))
  expect_identical(csv_data$recommendationid, saved$reviews_final$recommendationid)
  expect_identical(csv_data$review_api, saved$reviews_final$review_api)
  expect_true(any(grepl("Emoji inventory", readLines(report, encoding = "UTF-8"))))
  expect_false(dir.exists(file.path(root, "03_report")))
  expect_false(dir.exists(file.path(root, "report", "tables")))
  unlink(root, recursive = TRUE)
})


test_that("ambiguous contraction suffixes do not produce stray s or d", {
  x <- course_regex_clean("That's good. It's free. I'd play the game's campaign.")$text
  expect_equal(x, "That good It free I play the game campaign")
  expect_false(any(strsplit(clean_dictionary_review("It's free. That's great."), " ")[[1]] %in% c("s", "d")))
  expect_equal(clean_dictionary_review("I don't like it"), "not like")
  expect_equal(light_clean("It's great!"), "It's great!")
})

test_that("known numbered game titles retain their sequel", {
  expect_match(course_regex_clean("Diablo 2 and PoE 2")$text, "diablo two and poe two")
  expect_match(normalise_text("Diablo 2 and Path of Exile 2"), "diablo two and path of exile two")
  expect_equal(light_clean("Diablo 2"), "Diablo 2")
  expect_equal(course_regex_clean("60 FPS, 100 hours")$text, "FPS hours")
  expect_equal(course_regex_clean("Good https://example.com/caf\u00e9 Amazing")$text,
               "Good Amazing")
})

test_that("fresh session loads separate dictionary and prefers emoji.csv", {
  root <- tempfile("dictionary_project_")
  dir.create(file.path(root, "01_data", "dictionaries"), recursive = TRUE)
  dir.create(file.path(root, "02_code", "dictionaries_R"), recursive = TRUE)
  file.copy(script, file.path(root, "02_code", "clean_data.R"))
  file.copy(dictionary_file, file.path(root, "02_code", "dictionaries_R", "dictionary_words.R"))
  write.csv(data.frame(emoji = c("\U0001F525", "\u274c"), Freq = c(1, 1),
                       category = c("love", "no, flase ")),
            file.path(root, "01_data", "dictionaries", "emoji.csv"),
            row.names = FALSE, fileEncoding = "UTF-8")
  write.csv(data.frame(emoji = "\U0001F525", category = "unknown"),
            file.path(root, "01_data", "dictionaries", "emoji_categories.csv"),
            row.names = FALSE, fileEncoding = "UTF-8")
  local_env <- new.env(parent = globalenv())
  local_env$FUNCTIONS_ONLY <- TRUE
  old <- getwd()
  tryCatch({
    setwd(root)
    source("02_code/clean_data.R", local = local_env, encoding = "UTF-8")
    expect_true("gameplay" %in% local_env$gaming_words)
    expect_true(all(local_env$required_lists %in%
                      ls(envir = local_env$dictionary_env, all.names = TRUE)))
    expect_equal(local_env$emoji_category("\U0001F525"), "love")
    expect_equal(local_env$emoji_category("\u274c"), "no/false")
    expect_equal(basename(local_env$emoji_file), "emoji.csv")
    expect_equal(local_env$light_clean("GOOD! \U0001F525"), "GOOD! \U0001F525")
    expect_equal(local_env$clean_review("good \U0001F525"), "good love")
    expect_false(local_env$RUN_PIPELINE)
    setwd(file.path(root, "02_code"))
    expect_equal(local_env$project_root(), normalizePath(root))
  }, finally = { setwd(old); unlink(root, recursive = TRUE) })
})
}, envir = workspace)
