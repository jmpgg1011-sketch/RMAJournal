# Question 38. Compare sentiment distribution between Instagram, Facebook and X. Create a proportional stacked bar chart and summarize platform-wise differences.
# Dataset: P7_retail_social_media.csv
# setwd("path/to/datasets")

data <- read.csv("P7_retail_social_media.csv")
data$clean <- gsub("[[:punct:]]", "", tolower(data$Comment))
negative <- "late|slow|poor|disappointed|bad|damaged|worst"
positive <- "love|great|amazing|excellent|beautiful|happy|recommend"
data$Sentiment <- ifelse(grepl(negative, data$clean), "Negative",
                  ifelse(grepl(positive, data$clean), "Positive", "Neutral"))
p <- round(prop.table(table(data$Platform, data$Sentiment), 1) * 100, 1)
p
barplot(t(p), col = c("red", "grey", "green"), legend.text = TRUE,
        args.legend = list(x = "topright", cex = 0.7), main = "Sentiment % by Platform")
