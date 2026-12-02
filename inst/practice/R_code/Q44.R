# Question 44. Calculate Recency, Frequency and Monetary value for each customer using 1 December 2025 as the reference date. Present the RFM table.
# Dataset: P9_retail_transactions_rfm.csv
# setwd("path/to/datasets")

library(dplyr)
data <- read.csv("P9_retail_transactions_rfm.csv")
data$Transaction_Date <- as.Date(data$Transaction_Date)
ref <- as.Date("2025-12-01")
rfm <- data %>% group_by(Customer_ID) %>%
  summarise(Recency = as.numeric(ref - max(Transaction_Date)),
            Frequency = n(), Monetary = sum(Amount))
head(rfm, 10)
summary(rfm[, -1])
