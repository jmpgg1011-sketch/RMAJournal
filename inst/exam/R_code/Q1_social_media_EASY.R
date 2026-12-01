# Q1. Social Media Engagement and Sentiment Analysis (20 Marks)
# Dataset: 01_social_media.csv
# setwd("C:/path/to/Datasets")

# ---- Task 1: Import, inspect and handle missing values (3) ----
data <- read.csv("01_social_media.csv")
str(data)
colSums(is.na(data))        # missing values in each column
data <- na.omit(data)       # remove rows with missing values

# ---- Task 2: Total and average engagement per platform (4) ----
data$Engagement <- data$Likes + data$Shares + data$Comments
tapply(data$Engagement, data$Platform, sum)    # total
tapply(data$Engagement, data$Platform, mean)   # average

# ---- Task 3: Sentiment distribution (4) ----
table(data$Sentiment)
prop.table(table(data$Sentiment)) * 100        # percentage
table(data$Platform, data$Sentiment)

# ---- Task 4: Visualisations (4) ----
barplot(tapply(data$Engagement, data$Platform, mean), col = "skyblue",
        main = "Average Engagement by Platform")
barplot(table(data$Sentiment, data$Platform), beside = TRUE, legend = TRUE,
        col = c("red", "grey", "green"), ylim = c(0, 40), main = "Sentiment by Platform")
