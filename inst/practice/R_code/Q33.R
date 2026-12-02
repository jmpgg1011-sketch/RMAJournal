# Question 33. Clean the Comment text and classify comments as Positive, Negative or Neutral using a word-based sentiment method. Calculate sentiment percentages and visualize the results.
# Dataset: P7_retail_social_media.csv
# setwd("path/to/datasets")

data <- read.csv("P7_retail_social_media.csv")
data$clean <- gsub("[[:punct:]]", "", tolower(data$Comment))
negative <- "late|slow|poor|disappointed|bad|damaged|worst"
positive <- "love|great|amazing|excellent|beautiful|happy|recommend"
data$Sentiment <- ifelse(grepl(negative, data$clean), "Negative",
                  ifelse(grepl(positive, data$clean), "Positive", "Neutral"))
round(prop.table(table(data$Sentiment)) * 100, 1)
barplot(table(data$Sentiment), col = c("red", "grey", "green"), main = "Comment Sentiment")
