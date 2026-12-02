# Question 36. Calculate average Likes, Shares and Comments_Count by Platform. Identify the platform with the highest engagement and provide a marketing recommendation.
# Dataset: P7_retail_social_media.csv
# setwd("path/to/datasets")

data <- read.csv("P7_retail_social_media.csv")
aggregate(cbind(Likes, Shares, Comments_Count) ~ Platform, data = data, FUN = mean)
