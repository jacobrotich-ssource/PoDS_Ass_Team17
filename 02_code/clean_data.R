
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

load("01_data/raw/gamereviews.RData")
cat("Reviews loaded:", nrow(gamereviews), "\n")
# head(gamereviews)

# Data quality check: ALWAYS look before you clean 
print(dim(gamereviews))                    # rows, columns
print(names(gamereviews))                  # column names
print(colSums(is.na(gamereviews)))         # missing values per column
cat("Duplicated IDs:", sum(duplicated(gamereviews$recommendationid)), "\n") #no duplicated ids found
sum(is.na(gamereviews$recommendationid))

# check an example ,
demo <- "I DON’T like the servers!!! 😡 But the graphics are AMAZING [b]10/10[/b] https://x.com"

cat("\n0 original      :", demo, "\n")
