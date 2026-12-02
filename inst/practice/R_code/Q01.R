# Question 1. Import the customer marketing dataset into R. Inspect its dimensions, structure and variable types. Identify missing values in every column, replace missing numeric values using the column median, and present descriptive statistics for Income and the six product-spending variables.
# Dataset: P1_superstore_customer_marketing.csv
# setwd("path/to/datasets")

data <- read.csv("P1_superstore_customer_marketing.csv")
dim(data)
str(data)
colSums(is.na(data))                                   # missing values per column
for (col in names(data)) if (is.numeric(data[[col]]))
  data[[col]][is.na(data[[col]])] <- median(data[[col]], na.rm = TRUE)   # fill with median
colSums(is.na(data))                                   # now all 0
summary(data[, c("Income", "MntWines", "MntFruits", "MntMeatProducts", "MntFishProducts", "MntSweetProducts", "MntGoldProds")])
