# collect_data.R:
# 1. Connects to Steam and SteamSpy APIs
# 2. Download SteamSpy top 100 game data
# 3. Download Path of Exile game details
# 4. Download Steam review summary information
# 5. Download individual Steam reviews
# 6. Select useful information from each response
# 7. Convert the extracted information into data frames
# 8. Save raw and simplified datasets
# The assigned game is Path of Exile.
# Steam App ID: 238960


# Below ,clear the workspace - prevention of old variables
# from interfering with this script.

rm(list = ls())


# 2. Load packages

library(httr)       # Used to send requests to APIs.
library(jsonlite)   # Used to convert JSON into R objects.
library(lubridate)  # Used to convert Unix timestamps into dates.


# 3. Configuration

# Steam App ID for the assigned game.

GAME_ID <- 238960L


# Number of review batches to request.

N_BATCH <- 100L


# Maximum number of reviews requested per batch.

REVIEWS_PER_BATCH <- 100L


# Steam review API endpoint.
#i used paste0() to combine the base URL and the specific endpoint for getting app reviews from the Steam API. 
# This allows for easy modification of the base URL or endpoint if needed in the future.
# th
#3 apis used 
#What the game is — Steam Store API

#How popular it appears to be — SteamSpy

#What players say about it — Steam Reviews API

reviews_endpoint <- paste0(
  "https://api.steampowered.com/",
  "IUserReviewsService/GetAppReviews/v1/"
)

#info on path of exile api endpoint:
# https://api.steampowered.com/IUserReviewsService/GetAppReviews/v1/?appid=238960&....

store_endpoint <- paste0(
  "https://store.steampowered.com/api/appdetails/"
)


# SteamSpy API endpoint.

steamspy_endpoint <- "https://steamspy.com/api.php"


# 4. Create output folder and file paths

print("Current working directory:")
print(getwd())


output_folder <- file.path(
  "01_data",
  "raw"
)


# Create the output folder if it does not already exist.

dir.create(
  output_folder,
  recursive = TRUE,
  showWarnings = FALSE
)


# Complete file paths.
#for each dataset, we create two file paths: 
#one for the RData format and one for the CSV format.

#The SteamSpy top-100-games dataset- in r.data and csv formats
top100_rdata_file <- file.path(
  output_folder,
  "top100.RData"
)

top100_csv_file <- file.path(
  output_folder,
  "top100.csv"
)

#here, we create file paths for the gamedetails dataset in RData format,
#Official Path of Exile details from the Steam Store API
gamedetails_rdata_file <- file.path(
  output_folder,
  "gamedetails.RData"
)

#A smaller summary of important game information -in both formats
gamesummary_rdata_file <- file.path(
  output_folder,
  "gamesummary.RData"
)

gamesummary_csv_file <- file.path(
  output_folder,
  "gamesummary.csv"
)

#here, we create file paths for the gamereviews dataset in both RData and CSV formats.
gamereviews_rdata_file <- file.path(
  output_folder,
  "gamereviews.RData"
)

gamereviews_csv_file <- file.path(
  output_folder,
  "gamereviews.csv"
)

#The overall review summary returned by Steam - in  both formats
query_summary_rdata_file <- file.path(
  output_folder,
  "query_summary.RData"
)

query_summary_csv_file <- file.path(
  output_folder,
  "query_summary.csv"
)

# Inspect API responses

# A. Steam Store API

store_response <- GET(
  store_endpoint,
  query = list(
    appids = GAME_ID
  )
)

stop_for_status(store_response)

store_data <- content(
  store_response,
  as = "parsed"
)

cat("\n STORE API \n")
cat("Top-level names:\n")
print(names(store_data))

cat("\nStructure of store_data:\n")
str(store_data, max.level = 3)

cat("\nNames inside the game ID:\n")
print(names(store_data[[as.character(GAME_ID)]]))

cat("\nNames inside the game data:\n")
print(
  names(
    store_data[[as.character(GAME_ID)]][["data"]]
  )
)


# B. Steam Reviews API

reviews_response <- GET(
  reviews_endpoint,
  query = list(
    appid = GAME_ID,
    json = 1,
    language = "all",
    filter = "recent",
    num_per_page = 10
  )
)

stop_for_status(reviews_response)

reviews_data <- content(
  reviews_response,
  as = "parsed"
)

cat("\n REVIEWS API \n")
cat("Top-level names:\n")
print(names(reviews_data))

cat("\nStructure of reviews_data:\n")
str(reviews_data, max.level = 3)


# C. SteamSpy API

steamspy_response <- GET(
  steamspy_endpoint,
  query = list(
    request = "appdetails",
    appid = GAME_ID
  )
)

stop_for_status(steamspy_response)

steamspy_data <- content(
  steamspy_response,
  as = "parsed"
)

cat("\n STEAMSPY API \n")
cat("Top-level names:\n")
print(names(steamspy_data))

cat("\nStructure of steamspy_data:\n")
str(steamspy_data, max.level = 3)


# Stop before the rest of the script

stop(
  "Inspection finished. "
)

