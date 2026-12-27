
# 02_clean_data.R   (clean the reviews)
#   INPUT : 01_data/raw/gamereviews.RData
#   OUTPUT: 01_data/reviews_final.RData  (object: reviews_final)

#  key idea , Cleaning = making the same word look the same.
# I KEEP THREE VERSIONS OF EVERY REVIEW (never overwrite the original)
#   review        the original text                -> for reading / quoting
#   review_api    lightly cleaned, still a sentence -> for RoBERTa, which infact requires almost not cleaning at all
#   review_clean  heavily cleaned word list         -> for the dictionaries

#order of cleaning matters, the order i will use -> load data ->check data quality eg missing vals -> 

rm(list = ls())
library(stopwords)      # ready-made list of very common English words
library(tidyverse)

load("01_data/raw/gamereviews.RData")
cat("Reviews loaded:", nrow(gamereviews), "\n")
# head(gamereviews)

# Data quality check: ALWAYS look before you clean 
print(dim(gamereviews))                    # rows, columns
print(names(gamereviews))                  # column names
print(colSums(is.na(gamereviews)))         # missing values per column
cat("Duplicated IDs:", sum(duplicated(gamereviews$recommendationid)), "\n") #no duplicated ids found
sum(is.na(gamereviews$recommendationid)) #no null vals(ids) yay!
duplicate_rows <- duplicated(gamereviews)
cat("duplizieren rows", sum(is.na(duplicate_rows))) #no duplicate rows
#missing ids
missing_id <- is.na(gamereviews$recommendationid) |
              trimws(gamereviews$recommendationid) == "" #could be NA or an empty string
cat("missing ids :", sum(missing_id)) #no duplicate rows

duplicate_text <- duplicated(gamereviews$review) #see  duplicate text
cat("duplicate text :", sum(duplicate_rows)) #no duplicate texts
missing_text <- is.na(gamereviews$review) #see missing text
cat("duplicate text :", sum(missing_text)) 



# check an example ,
# demo <- "I DON’T like the servers!!! 😡 But the graphics are AMAZING [b]10/10[/b] https://x.com"

# cat("\n0 original      :", demo, "\n")
 
# 4. Create a report file -if in root folder ,the file would host all notes in text of the report

report_file <- "03_report/phase1_inspection.txt"

sink(report_file, split = TRUE)

cat("PHASE I — DATASET INSPECTION REPORT\n")
cat("=\n\n")


############
library(tidyverse)
library(tidymodels)
library(recipes)
library(textrecipes)

set.seed(123)

# ------------------------------------------------------------
# 1. Load data
# ------------------------------------------------------------

load("01_data/raw/gamereviews.RData")

if (!exists("gamereviews")) {
  stop("The object 'gamereviews' was not found after loading the RData file.")
}

if (!"review" %in% names(gamereviews)) {
  stop("The column 'review' was not found in gamereviews.")
}

cat("Reviews loaded:", nrow(gamereviews), "\n")
cat("Columns:", ncol(gamereviews), "\n")


# ------------------------------------------------------------
# 2. Prepare usable review text
# ------------------------------------------------------------

reviews_for_text <- gamereviews %>%
  mutate(
    review = as.character(review)
  ) %>%
  filter(
    !is.na(review),
    str_trim(review) != ""
  )

cat("Usable reviews:", nrow(reviews_for_text), "\n")


# ------------------------------------------------------------
# 3. Create spam-warning indicators
# ------------------------------------------------------------

reviews_for_text <- reviews_for_text %>%
  mutate(

    # Repeated review text
    repeated_text =
      duplicated(review) |
      duplicated(review, fromLast = TRUE),

    # Weak signal because genuine reviews can be short
    very_short_review =
      str_length(str_squish(review)) < 10,

    # Strong signal
    contains_link =
      str_detect(
        review,
        regex(
          "https?://|www\\.|discord\\.gg|t\\.me/|bit\\.ly/",
          ignore_case = TRUE
        )
      ),

    # Strongest signal
    promotional_language =
      str_detect(
        review,
        regex(
          paste(
            "click here",
            "buy now",
            "limited offer",
            "claim your prize",
            "free money",
            "you are a winner",
            "you've won",
            "you have won",
            "giveaway winner",
            "join our giveaway",
            "promo code",
            "use code",
            "special discount",
            "exclusive offer",
            "earn money",
            "make money fast",
            "visit our website",
            "subscribe and win",
            sep = "|"
          ),
          ignore_case = TRUE
        )
      )
  )


# ------------------------------------------------------------
# 4. Calculate weighted spam scores
# ------------------------------------------------------------

reviews_for_text <- reviews_for_text %>%
  mutate(

    # Weights:
    # repeated text = 1
    # very short review = 1
    # link = 3
    # promotional language = 5

    score_repeated_text =
      if_else(repeated_text, 1L, 0L),

    score_very_short =
      if_else(very_short_review, 1L, 0L),

    score_link =
      if_else(contains_link, 3L, 0L),

    score_promotional =
      if_else(promotional_language, 5L, 0L),

    spam_score =
      score_repeated_text +
      score_very_short +
      score_link +
      score_promotional,

    # Maximum possible score = 1 + 1 + 3 + 5 = 10
    score_percentage =
      round((spam_score / 10) * 100, 1)
  )


# ------------------------------------------------------------
# 5. Assign risk categories
# ------------------------------------------------------------

reviews_for_text <- reviews_for_text %>%
  mutate(
    spam_risk = case_when(
      spam_score >= 5 ~ "high",
      spam_score >= 3 ~ "medium",
      spam_score >= 1 ~ "low",
      TRUE ~ "none"
    )
  )


# ------------------------------------------------------------
# 6. Create spam candidates
# ------------------------------------------------------------

# Score of 3 or higher:
# - link alone qualifies
# - promotional language alone qualifies
# - repeated text plus short text does not qualify by itself

spam_candidates <- reviews_for_text %>%
  filter(spam_score >= 3) %>%
  arrange(
    desc(spam_score),
    desc(promotional_language),
    desc(contains_link),
    desc(repeated_text)
  )

candidate_percentage <- round(
  nrow(spam_candidates) / nrow(reviews_for_text) * 100,
  2
)

cat("Spam candidates:", nrow(spam_candidates), "\n")
cat(
  "Spam candidates as percentage of usable reviews:",
  candidate_percentage,
  "%\n"
)


# ------------------------------------------------------------
# 7. Print summaries safely
# ------------------------------------------------------------

signal_summary <- reviews_for_text %>%
  summarise(
    repeated_text = sum(repeated_text),
    very_short_review = sum(very_short_review),
    contains_link = sum(contains_link),
    promotional_language = sum(promotional_language),
    high_risk = sum(spam_risk == "high"),
    medium_risk = sum(spam_risk == "medium"),
    low_risk = sum(spam_risk == "low"),
    no_signal = sum(spam_risk == "none")
  )

cat("\nSignal summary:\n")
write.table(
  signal_summary,
  row.names = FALSE,
  col.names = TRUE,
  quote = FALSE,
  na = "NA"
)

score_summary <- reviews_for_text %>%
  count(spam_score, spam_risk, sort = TRUE)

cat("\nScore summary:\n")
write.table(
  score_summary,
  row.names = FALSE,
  col.names = TRUE,
  quote = FALSE,
  na = "NA"
)


# ------------------------------------------------------------
# 8. Print the 10 highest-scoring spam candidates
# ------------------------------------------------------------

cat("\n========================================\n")
cat("TOP 10 HIGHEST-SCORING SPAM CANDIDATES\n")
cat("========================================\n")

if (nrow(spam_candidates) == 0) {

  cat("No spam candidates were found.\n")

} else {

  top_10_spams <- spam_candidates %>%
    slice_head(n = min(10, nrow(spam_candidates))) %>%
    mutate(
      review_percentage_of_dataset =
        round(100 / nrow(reviews_for_text), 2)
    ) %>%
    select(
      recommendationid,
      review,
      spam_score,
      score_percentage,
      spam_risk,
      repeated_text,
      very_short_review,
      contains_link,
      promotional_language
    )

  # This avoids the na.print error
  write.table(
    top_10_spams,
    row.names = FALSE,
    col.names = TRUE,
    quote = FALSE,
    na = "NA"
  )

  cat(
    "\nThe displayed reviews represent ",
    round(nrow(top_10_spams) / nrow(reviews_for_text) * 100, 2),
    "% of all usable reviews.\n",
    sep = ""
  )
}


# ------------------------------------------------------------
# 9. Print the top 10 reviews individually
# ------------------------------------------------------------

cat("\n========================================\n")
cat("TOP 10 REVIEW TEXT\n")
cat("========================================\n")

if (nrow(spam_candidates) > 0) {

  top_10_text <- spam_candidates %>%
    slice_head(n = min(10, nrow(spam_candidates)))

  for (i in seq_len(nrow(top_10_text))) {

    cat("\n----------------------------------------\n")
    cat("Rank:", i, "\n")
    cat("ID:", top_10_text$recommendationid[i], "\n")
    cat("Spam score:", top_10_text$spam_score[i], "/ 10\n")
    cat("Score percentage:", top_10_text$score_percentage[i], "%\n")
    cat("Risk:", top_10_text$spam_risk[i], "\n")
    cat("Repeated text:", top_10_text$repeated_text[i], "\n")
    cat("Very short:", top_10_text$very_short_review[i], "\n")
    cat("Contains link:", top_10_text$contains_link[i], "\n")
    cat(
      "Promotional language:",
      top_10_text$promotional_language[i],
      "\n"
    )
    cat("Review:", top_10_text$review[i], "\n")
  }
}


# ------------------------------------------------------------
# 10. Promotional candidates
# ------------------------------------------------------------

promotional_candidates <- reviews_for_text %>%
  filter(promotional_language) %>%
  arrange(desc(spam_score)) %>%
  select(
    recommendationid,
    review,
    spam_score,
    score_percentage,
    spam_risk,
    contains_link,
    promotional_language
  )

cat("\nPromotional candidates:", nrow(promotional_candidates), "\n")

if (nrow(promotional_candidates) > 0) {
  cat("\nFirst 10 promotional candidates:\n")

  write.table(
    head(promotional_candidates, 10),
    row.names = FALSE,
    col.names = TRUE,
    quote = FALSE,
    na = "NA"
  )
}


# ------------------------------------------------------------
# 11. Normal reviews for comparison
# ------------------------------------------------------------

normal_reviews <- reviews_for_text %>%
  filter(spam_score == 0)

cat(
  "\nReviews with no warning signals:",
  nrow(normal_reviews),
  "\n"
)

if (nrow(normal_reviews) > 0) {

  normal_sample <- normal_reviews %>%
    slice_sample(n = min(20, nrow(normal_reviews))) %>%
    select(
      recommendationid,
      review,
      spam_score,
      spam_risk
    )

  cat("\nSample of normal reviews:\n")

  write.table(
    normal_sample,
    row.names = FALSE,
    col.names = TRUE,
    quote = FALSE,
    na = "NA"
  )
}


# ------------------------------------------------------------
# 12. Text preprocessing
# ------------------------------------------------------------

review_recipe <- recipe(
  ~ review,
  data = reviews_for_text
) %>%
  step_mutate(
    review = str_to_lower(review)
  ) %>%
  step_tokenize(review) %>%
  step_stopwords(review) %>%
  step_tokenfilter(
    review,
    max_tokens = 1000
  ) %>%
  step_tfidf(review) %>%
  recipes::step_zv(all_predictors())

review_recipe_prepped <- prep(
  review_recipe,
  verbose = TRUE
)

review_matrix <- bake(
  review_recipe_prepped,
  new_data = NULL
)

cat("\nProcessed text dimensions:\n")
cat(
  "Rows:",
  nrow(review_matrix),
  "Columns:",
  ncol(review_matrix),
  "\n"
)

cat("\nPreprocessing completed successfully.\n")