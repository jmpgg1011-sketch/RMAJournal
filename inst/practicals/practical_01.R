# RMAJournal - Practical 1: Tabulate and Summarize Marketing Data
# Run line by line in RStudio.

# Aim:  Learn how to tabulate and summarize marketing data using R.
# a. Clean and preprocess the marketing data.
# b. Generate a simple histogram plot to visualize data distribution.
# c. Use tabulation and summary functions to gain insights from the data.
# d. Interpret the findings and discuss the implications for marketing analysis.
# Datasets used:
# 1. Superstore Dataset
# 2. E-Commerce Dataset
# 3. Retail Mall Dataset
# Step 0- Install and Load the Library
if (!require("tidyverse")) install.packages("tidyverse")
library(tidyverse)
# 1-  Using Superstore Dataset:
superstore_data <- read.csv(
  system.file("extdata", "superstore_data.csv", package = "RMAJournal")
)
dim(superstore_data)
names(superstore_data)
head(superstore_data)
tail(superstore_data)
str(superstore_data)
missing_values <- colSums(is.na(superstore_data))
missing_values
for (col in names(superstore_data)) {
  if (sum(is.na(superstore_data[[col]])) > 0 &&
      is.numeric(superstore_data[[col]])) {
superstore_data[[col]][is.na(superstore_data[[col]])] <-
      mean(superstore_data[[col]], na.rm = TRUE)}}
colSums(is.na(superstore_data))
selected_data <- superstore_data[, c(
  "Year_Birth", "Marital_Status", "Education", "Dt_Customer",
  "Recency", "NumStorePurchases", "NumWebPurchases","NumWebVisitsMonth")]
nrow(selected_data)
selected_data <- unique(selected_data)
nrow(selected_data)
date_col <- as.Date(selected_data$Dt_Customer, format = "%m/%d/%y")
date_col[is.na(date_col)] <- as.Date(
  selected_data$Dt_Customer[is.na(date_col)], format = "%d-%m-%Y")
selected_data$Dt_Customer <- date_col
sum(is.na(selected_data$Dt_Customer))
selected_data$Year_Birth <- as.numeric(as.character(selected_data$Year_Birth))
str(selected_data)
current_year <- as.numeric(format(Sys.Date(), "%Y"))
selected_data$Age <- current_year - selected_data$Year_Birth
      hist(selected_data$Age,
     main   = "Histogram of Customer Age (Superstore)",
     xlab   = "Age",
     ylab   = "Frequency",
     col    = "salmon",
     border = "black")
hist(selected_data$Recency,
     main   = "Histogram of Recency (Superstore)",
     xlab   = "Recency (days since last purchase)",
     ylab   = "Frequency",
     col    = "lightblue",
     border = "black")
summary(superstore_data)
summary(selected_data[, c("Age", "Recency", "NumStorePurchases", "NumWebPurchases",
                          "NumWebVisitsMonth")])
table(selected_data$NumWebPurchases)
table(selected_data$NumStorePurchases)
