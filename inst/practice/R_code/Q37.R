# Question 37. Identify the five most frequent words in customer comments after removing common stop words. Create a frequency plot or word cloud and interpret the result.
# Dataset: P7_retail_social_media.csv
# setwd("path/to/datasets")

data <- read.csv("P7_retail_social_media.csv")
words <- unlist(strsplit(gsub("[[:punct:]]", "", tolower(data$Comment)), " "))
stop  <- c("the", "and", "is", "a", "with", "was", "this", "in", "of", "to", "very", "for", "when", "next", "new")
words <- words[!words %in% stop & words != ""]
top5  <- head(sort(table(words), decreasing = TRUE), 5)
top5
barplot(top5, col = "orange", main = "Top 5 Words")
