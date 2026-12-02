# Question 34. Calculate Total_Engagement as Likes + Shares + Comments_Count. Compare average engagement across platforms and create a bar chart.
# Dataset: P7_retail_social_media.csv
# setwd("path/to/datasets")

data <- read.csv("P7_retail_social_media.csv")
data$Total_Engagement <- data$Likes + data$Shares + data$Comments_Count
eng <- sort(tapply(data$Total_Engagement, data$Platform, mean), decreasing = TRUE)
eng
barplot(eng, col = "skyblue", main = "Average Engagement by Platform")
