********
rm(list = ls()) # Clear the workspace by removing all objects from the  rent environment.

# Load required  libraries for data colection
# library(dplyr) #for tables eg. filtering, and data manipulation
# library(tidyr) #for cleaning
# library(readr) #for reading data files
library(lubridate) #for date and time operations
library(jsonlite) #for JSON data handling
library(httr) #for HTTP requests

#configuration of paths
base_dir <- '.' #project set to root

GAME_ID <- '238960L'
N_BATCH <- 100 # Number of batches for group 17 Maximum number of requests (each returns up to 100 reviews)
cursor = '*' # Cursor for pagination, initially set to '*' to start from the beginning

#the endpoint for the Steam API to retrieve user reviews for a specific game using its unique identifier thats is the(GAME_ID)
endpoint <- 'https://api.steampowered.com/IUserReviewsService/GetAppReviews/v1/'

#Prepare the input JSON for the API request
input_json <- toJSON(list(
  appid        = GAME_ID,
  filter       = 1L,
  languages    = list("english"),
  cursor       = cursor,
  num_per_page = 100L
), auto_unbox = TRUE)


# Prepare the input JSON for the API request
rev.request <- GET(
  url = endpoint, 

  # Becomes part of the URL
  query = list(
    input_json = input_json
  ),

  # get HTTP metadata
  add_headers(
    Accept = "application/json",
    `User-Agent` = "steam-review-analysis/1.0"
  ),

  # Also a request configuration
  timeout(30)
)

# Check HTTP status, if the request failed, 
 #stop execution and display an error message with the status 
# code and message.***

if (http_error(rev.request)) {
  stop(
    "HTTP request failed. Status: ",
    status_code(rev.request),
    "\nMessage: ",
    http_status(rev.request)$message
  )
}


# Read the JSON response
reviews.raw <- content(
  rev.request,
  as = "text",
  encoding = "UTF-8" #UTF-8 encoding- ensures text is correctly interpreted, esp. for non-ASCII characters
)

reviews.list <- fromJSON(reviews.raw)
#inspect the structure of the reviews.list object to understand its contents and hierarchy
# Check the main parts of the response

# Inspect the structure of the complete response
str(reviews.list, max.level = 4)

# Check  top-level names
names(reviews.list)

# Check the names inside the response
names(reviews.list$response)

# Check whether reviews exist
if (!is.null(reviews.list$response$reviews)) {
  cat("Number of reviews:", length(reviews.list$response$reviews), "\n")

  # Display the first review
  print(reviews.list$response$reviews[[1]])

  # Display the first review's text
  cat(
    reviews.list$response$reviews[[1]]$review,
    "\n"
  )
} else {
  cat("No reviews were found inside reviews.list$response.\n")
}

# Display the query summary if it exists
if (!is.null(reviews.list$response$query_summary)) {
  print(reviews.list$response$query_summary)
}

