# Question 49. Calculate customer Recency and Frequency, rank customers by these measures and identify customers who may need a reactivation campaign.
# Dataset: P9_retail_transactions_rfm.csv
# setwd("path/to/datasets")

library(dplyr)
data <- read.csv("P9_retail_transactions_rfm.csv")
data$Transaction_Date <- as.Date(data$Transaction_Date)
ref <- as.Date("2025-12-01")
rfm <- data %>% group_by(Customer_ID) %>%
  summarise(Recency = as.numeric(ref - max(Transaction_Date)),
            Frequency = n(), Monetary = sum(Amount))
rfm$Recency_Rank   <- rank(-rfm$Recency, ties.method = "min")   # 1 = longest inactive
rfm$Frequency_Rank <- rank(-rfm$Frequency, ties.method = "min") # 1 = buys most
react <- rfm[rfm$Recency > 90, ]                                 # inactive > 90 days
nrow(react)
head(react[order(-react$Monetary), ], 10)                        # most valuable to win back
