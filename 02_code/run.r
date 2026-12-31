# Show all collected and processed files
list.files("01_data", recursive = TRUE)

# Inspect the game details
load("01_data/raw/gamesummary.RData")
names(gamesummary)
str(gamesummary, max.level = 2)

# Inspect the top 100 games
load("01_data/raw/top100.RData")
names(top100)
head(top100)

# Inspect the cleaned reviews
load("01_data/processed/reviews_final.RData")
names(reviews_final)
dim(reviews_final)