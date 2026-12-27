# to collect data 
# Collects data on Path of Exile (Steam App ID 238960) from three APIs:
#3 apis used ´
#   Steam Store API   - what the game is
#   SteamSpy API      - how popular it is
#   Steam Reviews API - what players say about it
# Collected and partially processed datasets are saved in 01_data/raw.

rm(list = ls()) # remove objects from current environment

library(httr)       # send requests to APIs
library(jsonlite)   # convert between JSON and R objects
library(lubridate)  # convert Unix timestamps to dates


# Settings 
INSPECT_ONLY <- FALSE  # TRUE = show the API responses, then stop
OVERWRITE    <- FALSE  # TRUE isto replace reviews that were saved earlier

GAME_ID           <- 238960L # team App ID assigned to Group 17
N_BATCH           <- 100L  # number of review pages to request
REVIEWS_PER_BATCH <- 100L  # 100 is the maximum Steam allows per page (max data will be about 100 * 100 -> 10k reviews, maybe lower because of api restrictions)

#the three apis as defined before
reviews_endpoint  <- "https://api.steampowered.com/IUserReviewsService/GetAppReviews/v1/"
store_endpoint    <- "https://store.steampowered.com/api/appdetails/"
steamspy_endpoint <- "https://steamspy.com/api.php"


# Output files 
output_folder <- file.path("01_data", "raw")  # relative to the working directory!
dir.create(output_folder, recursive = TRUE, showWarnings = FALSE) #create folders if they dont exist

output_path <- function(file_name) file.path(output_folder, file_name)

# avoid overwrite after more than 1st run
if (!INSPECT_ONLY &&
    file.exists(output_path("gamereviews.RData")) &&
    !OVERWRITE) {
  stop("Saved reviews found. Set OVERWRITE <- TRUE to replace them.")
}


# Helper functions 
# Send a request and turn the JSON answer into a nested list.
get_json <- function(url, query) {
  response <- GET(
    url,
    query = query,
    user_agent("steam-review-analysis/1.0"),
    timeout(30)  # give up if there is no answer after 30 seconds
  )
  stop_for_status(response)  # for  HTTP error such as 404 or 500

  text <- content(response, as = "text", encoding = "UTF-8")
  fromJSON(text, simplifyVector = FALSE)  # keep the nested list structure
}

# Request one page of reviews. This service expects its settings as one JSON string.
get_review_page <- function(cursor, per_page) {
  settings <- list(
    appid         = GAME_ID,
    filter        = 1L,               # 1 means most recent
    languages     = list("english"),  # must be a list also english
    purchase_type = 1L,               # all purchases
    cursor        = cursor,           # "*" means the first page - cursor based pagination
    num_per_page  = per_page
  )
  input <- toJSON(settings, auto_unbox = TRUE)
  get_json(reviews_endpoint, list(input_json = input))$response
}

# Return a field, or NA if it is missing.
get_value <- function(object, field) {
  value <- object[[field]]
  if (length(value) == 0) NA else value
}

# Join several values into one string,
collapse_values <- function(values) {
  if (length(values) == 0) return(NA_character_)
  paste(unlist(values), collapse = "; ") #use unlist because , convert list to vector
}


# Request game information -
store_data <- get_json(store_endpoint, list(appids = GAME_ID))

steamspy_game <- get_json(
  steamspy_endpoint,
  list(request = "appdetails", appid = GAME_ID)
)

# just inspect or look at the structure of the responses without downloading everything.
if (INSPECT_ONLY) {
  str(store_data, max.level = 3)
  str(steamspy_game, max.level = 2)
  str(get_review_page("*", 5L), max.level = 3)
  stop("Inspection finished. Set INSPECT_ONLY <- FALSE to collect the data.")
}

game_key <- as.character(GAME_ID)  # the Store API uses the ID as a text key

#  the Store can answer normally but still report no game data.
if (!isTRUE(store_data[[game_key]]$success)) {
  stop("The Steam Store did not return game details.")
}
gamedetails <- store_data[[game_key]]$data


#  SteamSpy top 100 games 

# Used to compare Path of Exile with other games. It may not be in this list.
top100_list <- get_json(steamspy_endpoint, list(request = "top100forever"))

text_fields   <- c("name", "developer", "publisher", "owners", "score_rank")
number_fields <- c("appid", "average_forever", "average_2weeks",
                   "median_forever", "median_2weeks", "ccu", "price",
                   "initialprice", "discount", "positive", "negative")

# Turn one game into one row.
convert_one_game <- function(game) {
  text_part <- lapply(setNames(nm = text_fields),
                      function(f) as.character(get_value(game, f)))
  number_part <- lapply(setNames(nm = number_fields),
                        function(f) as.numeric(get_value(game, f)))
  data.frame(c(text_part, number_part))
}

top100 <- do.call(rbind, lapply(top100_list, convert_one_game)) #do.call úsed to combine rows
rownames(top100) <- NULL

top100$appid        <- as.integer(top100$appid) #initial is a string
top100$price        <- top100$price / 100         # cents to dollars, initial data is in cents
top100$initialprice <- top100$initialprice / 100


# Game summary 
genre_names <- collapse_values(
  lapply(gamedetails$genres, function(genre) genre$description)
)

#Create a data frame containing game information
gamesummary <- data.frame(
  appid             = GAME_ID,
  name              = as.character(get_value(gamedetails, "name")),
  type              = as.character(get_value(gamedetails, "type")),
  required_age      = as.character(get_value(gamedetails, "required_age")),  # text: may be "17+"
  is_free           = as.logical(get_value(gamedetails, "is_free")),
  developers        = collapse_values(gamedetails$developers),
  publishers        = collapse_values(gamedetails$publishers),
  genres            = genre_names,
  release_date      = as.character(get_value(gamedetails$release_date, "date")),
  coming_soon       = as.logical(get_value(gamedetails$release_date, "coming_soon")),
  short_description = as.character(get_value(gamedetails, "short_description")),
  total_recs_store  = as.integer(get_value(gamedetails$recommendations, "total")),
  owners_steamspy   = as.character(get_value(steamspy_game, "owners"))
)


# Collect reviews -
# Turn one review into one row.
convert_one_review <- function(review) {
  author <- review$author

  data.frame( #Convert review fields to appropriate data types
    recommendationid    = as.character(get_value(review, "recommendationid")),
    review              = as.character(get_value(review, "review")),
    voted_up            = as.logical(get_value(review, "voted_up")),
    votes_up            = as.integer(get_value(review, "votes_up")),
    votes_funny         = as.integer(get_value(review, "votes_funny")),
    weighted_vote_score = as.numeric(get_value(review, "weighted_vote_score")),
    timestamp_created   = as.numeric(get_value(review, "timestamp_created")),
    timestamp_updated   = as.numeric(get_value(review, "timestamp_updated")),
    author_steamid                 = as.character(get_value(author, "steamid")),
    author_num_games_owned         = as.integer(get_value(author, "num_games_owned")),  # This field was missing in the API responses collected.
    author_num_reviews             = as.integer(get_value(author, "num_reviews")),
    author_playtime_forever        = as.numeric(get_value(author, "playtime_forever")),  # minutes
    author_playtime_last_two_weeks = as.numeric(get_value(author, "playtime_last_two_weeks")),
    author_playtime_at_review      = as.numeric(get_value(author, "playtime_at_review")),
    author_last_played             = as.numeric(get_value(author, "last_played"))
  )
}

cursor        <- "*"
all_batches   <- list()
query_summary <- NULL

for (batch in seq_len(N_BATCH)) {
  page <- get_review_page(cursor, REVIEWS_PER_BATCH)

  # Steam sends the overall totals with the first page only.
  if (batch == 1) query_summary <- page$query_summary

  # This stops the loop only, not the script: there are no more reviews.
  if (length(page$reviews) == 0) break

  all_batches[[batch]] <- do.call(rbind, lapply(page$reviews, convert_one_review))

  if (batch %% 10 == 0) message("Pages downloaded: ", batch)

  # Also leaves the loop only: there is no new page to move to.
  if (is.null(page$cursor) || page$cursor %in% c("", cursor)) break

  cursor <- page$cursor
  Sys.sleep(1)  # pause between requests to be polite to the server, reduce freq of unnecessary requests,
}

# nothing is downloaded- add astop
if (length(all_batches) == 0) stop("No reviews were collected.")

gamereviews <- do.call(rbind, all_batches)

# A review can appear twice if new ones arrive while we are paging.
gamereviews <- gamereviews[!duplicated(gamereviews$recommendationid), ]
rownames(gamereviews) <- NULL

# Convert Unix seconds to UTC date-times. A value of 0 means "no date".
for (column in c("timestamp_created", "timestamp_updated", "author_last_played")) {
  seconds <- gamereviews[[column]]
  seconds[which(seconds == 0)] <- NA
  gamereviews[[column]] <- as_datetime(seconds, tz = "UTC")
}

# Add review totals to the summary 
# These totals describe all matching reviews, not only the downloaded ones.
gamesummary$total_reviews_steam  <- as.integer(get_value(query_summary, "total_reviews"))
gamesummary$total_positive_steam <- as.integer(get_value(query_summary, "total_positive"))
gamesummary$total_negative_steam <- as.integer(get_value(query_summary, "total_negative"))
gamesummary$review_score_desc    <- as.character(get_value(query_summary, "review_score_desc"))


#  Save everything now to 01_data/raw
write_table <- function(data, file_name) {
  write.csv(data, output_path(file_name), row.names = FALSE, na = "")
}

save(top100, file = output_path("top100.RData"))
save(gamedetails, steamspy_game, file = output_path("gamedetails.RData"))
save(gamesummary, file = output_path("gamesummary.RData"))
save(gamereviews, query_summary, file = output_path("gamereviews.RData"))
save(query_summary, file = output_path("query_summary.RData"))

write_table(top100, "top100.csv")
write_table(gamesummary, "gamesummary.csv")
write_table(gamereviews, "gamereviews.csv")
write_table(as.data.frame(query_summary), "query_summary.csv")

message("Done. ", nrow(gamereviews), " reviews saved in ", output_folder)