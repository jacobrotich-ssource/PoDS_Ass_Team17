#btw not included in analysis because the detector is failing in this case 70% 
# some links embeded in real /good reviews 
#no good example of promotional message

library(tidyverse)

# 1. Load original data

load("01_data/raw/gamereviews.RData")

if (!exists("gamereviews")) {
  stop("The object 'gamereviews' was not found.")
}

required_columns <- c("recommendationid", "review") #will only use review metric to check spam  - id is just for referencing

missing_columns <- setdiff(
  required_columns,
  names(gamereviews)
)

if (length(missing_columns) > 0) {
  stop(
    "Missing required columns: ",
    paste(missing_columns, collapse = ", ")
  )
}


#  Define promotional-message pattern

promotional_pattern <- regex(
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
    "discord\\.gg",
    "t\\.me/",
    "https?://",
    "www\\.",
    "bit\\.ly/",
    sep = "|"
  ),
  ignore_case = TRUE
)


# Identify promotional spam only

spam_reviews <- gamereviews %>%
  mutate(
    review = as.character(review),

    is_promotional_spam = str_detect(
      coalesce(review, ""),
      promotional_pattern
    )
  ) %>%
  filter(is_promotional_spam) %>%
  select(
    recommendationid,
    review,
    is_promotional_spam
  )


# Display detected spam messages

cat(
  "Promotional spam detected:",
  nrow(spam_reviews),
  "\n"
)

if (nrow(spam_reviews) > 0) {

  cat("\nFirst 10 promotional spam messages:\n\n")

  spam_to_display <- spam_reviews %>%
    select(
      recommendationid,
      review
    ) %>%
    slice_head(n = 10)

  # Display the messages in the RStudio data viewer
  View(spam_to_display)

  # Also write them to the console
  write.table(
    as.data.frame(spam_to_display),
    row.names = FALSE,
    col.names = TRUE,
    quote = TRUE,
    na = "NA"
  )

} else {

  cat("No promotional spam was detected.\n")
}


# # Save spam IDs for the cleaning script

# spam_ids <- spam_reviews %>%
#   distinct(recommendationid) %>%
#   mutate(
#     recommendationid = as.character(recommendationid),
#     is_promotional_spam = TRUE
#   )

# dir.create(
#   "01_data/processed",
#   recursive = TRUE,
#   showWarnings = FALSE
# )

