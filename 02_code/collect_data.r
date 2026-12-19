********
rm(list = ls()) # Clear the workspace by removing all objects from the current environment.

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
N_BATCH <- 5 # Number of batches for group 17 Maximum number of requests (each returns up to 100 reviews)


