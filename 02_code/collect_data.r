# ==============================================================================
# File: 02_code/R/01_collect_data.R
# Project: Principles of Data Science — Mandatory Assignment
# Purpose: Collect Steam user reviews for the assigned game
# ==============================================================================

# Clear the current R environment
rm(list = ls())

# ------------------------------------------------------------------------------
# 1. Load required packages
# ------------------------------------------------------------------------------

library(lubridate)
library(jsonlite)
library(httr)

# ------------------------------------------------------------------------------
# 2. Configuration
# ------------------------------------------------------------------------------

# The project root directory.
# Change only this object if the script is run from another location.
base_dir <- "."

# Steam App ID for the assigned game
GAME_ID <- 238960L

# Maximum number of API requests.
# Each request can return up to 100 reviews.
N_BATCH <- 100L

# Number of reviews requested per API response
REVIEWS_PER_BATCH <- 100L

# Steam API endpoint for user reviews
endpoint <- paste0(
  "https://api.steampowered.com/",
  "IUserReviewsService/GetAppReviews/v1/"
)

# ------------------------------------------------------------------------------
# 3. Function to collect Steam reviews using cursor pagination
# ------------------------------------------------------------------------------

fetch_steam_reviews <- function(
    appid,
    n_batches = 100L,
    reviews_per_batch = 100L
) {

  # The initial cursor "*" tells Steam to start at the beginning
  cursor <- "*"

  # Create an empty list in which each API response will be stored
  review_batches <- vector("list", n_batches)

  # Keep track of how many batches were successfully downloaded
  batches_downloaded <- 0L

  # Repeat the request until the maximum number of batches is reached
  # or Steam returns no further reviews
  for (i in seq_len(n_batches)) {

    message("Requesting batch ", i, " of ", n_batches, "...")

    # Create the JSON request body
    input_json <- toJSON(
      list(
        appid = as.integer(appid),
        filter = 1L,
        languages = list("english"),
        cursor = cursor,
        num_per_page = as.integer(reviews_per_batch)
      ),
      auto_unbox = TRUE
    )

    # Send the request to Steam
    rev_request <- GET(
      url = endpoint,
      query = list(input_json = input_json),
      add_headers(
        Accept = "application/json",
        `User-Agent` = "steam-review-analysis/1.0"
      ),
      timeout(30)
    )

    # Stop immediately if Steam returns an HTTP error
    if (http_error(rev_request)) {
      stop(
        "HTTP request failed in batch ", i,
        ". Status: ", status_code(rev_request),
        "\nMessage: ", http_status(rev_request)$message
      )
    }

    # Read the response as UTF-8 text
    reviews_raw <- content(
      rev_request,
      as = "text",
      encoding = "UTF-8"
    )

    # Convert the JSON response into an R object
    reviews_json <- fromJSON(reviews_raw)

    # Check that the expected response structure exists
    if (
      is.null(reviews_json$response) ||
      is.null(reviews_json$response$reviews)
    ) {
      warning(
        "The expected review data was not found in batch ",
        i,
        ". Collection stopped."
      )
      break
    }

    # Extract the current batch of reviews
    current_reviews <- reviews_json$response$reviews

    # Stop if Steam returns an empty data frame
    if (
      !is.data.frame(current_reviews) ||
      nrow(current_reviews) == 0
    ) {
      message("No further reviews returned. Collection stopped.")
      break
    }

    # Convert selected variables to consistent data types
    current_reviews$recommendationid <- as.character(
      current_reviews$recommendationid
    )

    current_reviews$voted_up <- as.logical(
      current_reviews$voted_up
    )

    current_reviews$votes_up <- as.integer(
      current_reviews$votes_up
    )

    current_reviews$votes_funny <- as.integer(
      current_reviews$votes_funny
    )

    current_reviews$weighted_vote_score <- as.numeric(
      current_reviews$weighted_vote_score
    )

    # Convert Unix timestamps into readable date-time variables
    current_reviews$timestamp_created <- as_datetime(
      current_reviews$timestamp_created,
      origin = "1970-01-01",
      tz = "UTC"
    )

    current_reviews$timestamp_updated <- as_datetime(
      current_reviews$timestamp_updated,
      origin = "1970-01-01",
      tz = "UTC"
    )

    # The author information is returned as nested data.
    # Convert the author's last-played timestamp if that column exists.
    if ("author.last_played" %in% names(current_reviews)) {
      current_reviews$author.last_played <- as_datetime(
        current_reviews$author.last_played,
        origin = "1970-01-01",
        tz = "UTC"
      )
    }

    # Store the current batch
    batches_downloaded <- batches_downloaded + 1L
    review_batches[[batches_downloaded]] <- current_reviews

    message(
      "Batch ", i, " returned ",
      nrow(current_reviews),
      " reviews."
    )

    # Obtain the cursor for the next batch
    next_cursor <- reviews_json$response$cursor

    # Stop if Steam does not provide a usable new cursor
    if (
      is.null(next_cursor) ||
      length(next_cursor) == 0 ||
      is.na(next_cursor) ||
      next_cursor == "" ||
      identical(next_cursor, cursor)
    ) {
      message("No new cursor returned. Collection stopped.")
      break
    }

    # Move to the next position in the review collection
    cursor <- next_cursor

    # Wait briefly before the next request
    Sys.sleep(1)
  }

  # Remove unused list elements
  review_batches <- review_batches[
    seq_len(batches_downloaded)
  ]

  # Stop if no reviews were collected
  if (length(review_batches) == 0) {
    stop("No reviews were collected.")
  }

  # Combine all batches into one data frame
  gamereviews <- do.call(
    rbind,
    review_batches
  )

  # Remove duplicate reviews, if any
  gamereviews <- gamereviews[
    !duplicated(gamereviews$recommendationid),
    ,
    drop = FALSE
  ]

  # Reset row names
  rownames(gamereviews) <- NULL

  return(gamereviews)
}

# ------------------------------------------------------------------------------
# 4. Collect the reviews
# ------------------------------------------------------------------------------

message(
  "Starting collection of up to ",
  N_BATCH * REVIEWS_PER_BATCH,
  " reviews."
)

gamereviews <- fetch_steam_reviews(
  appid = GAME_ID,
  n_batches = N_BATCH,
  reviews_per_batch = REVIEWS_PER_BATCH
)

# ------------------------------------------------------------------------------
# 5. Inspect the collected data
# ------------------------------------------------------------------------------

message(
  "Collection complete. Number of unique reviews: ",
  nrow(gamereviews)
)

message(
  "Number of variables: ",
  ncol(gamereviews)
)

# Display the names of the collected variables
print(names(gamereviews))

# Display the first five review rows
print(
  gamereviews[
    seq_len(min(5, nrow(gamereviews))),
    ,
    drop = FALSE
  ]
)

# Display the first five review texts
print(
  head(gamereviews$review, 5)
)

# Display the number of positive and negative reviews
print(
  table(gamereviews$voted_up, useNA = "ifany")
)
