# Question 35. Compare Positive, Negative and Neutral sentiment across Product_Category. Create a stacked bar chart and identify the category requiring attention.
# Dataset: P7_retail_social_media.csv
# setwd("path/to/datasets")

data <- read.csv("P7_retail_social_media.csv")
data$clean <- gsub("[[:punct:]]", "", tolower(data$Comment))
negative <- "late|slow|poor|disappointed|bad|damaged|worst"
positive <- "love|great|amazing|excellent|beautiful|happy|recommend"
data$Sentiment <- ifelse(grepl(negative, data$clean), "Negative",
                  ifelse(grepl(positive, data$clean), "Positive", "Neutral"))
tab <- table(data$Product_Category, data$Sentiment)
tab
round(prop.table(tab, 1) * 100, 1)
barplot(t(tab), col = c("red", "grey", "green"), legend.text = TRUE,
        args.legend = list(x = "topright", cex = 0.7), main = "Sentiment by Category")
