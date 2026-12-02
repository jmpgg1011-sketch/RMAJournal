# Question 46. Create a bar chart of total Monetary value by customer and identify the five highest-value customers. Explain how the business can retain them.
# Dataset: P9_retail_transactions_rfm.csv
# setwd("path/to/datasets")

library(dplyr)
data <- read.csv("P9_retail_transactions_rfm.csv")
data$Transaction_Date <- as.Date(data$Transaction_Date)
ref <- as.Date("2025-12-01")
rfm <- data %>% group_by(Customer_ID) %>%
  summarise(Recency = as.numeric(ref - max(Transaction_Date)),
            Frequency = n(), Monetary = sum(Amount))
rfm <- rfm[order(-rfm$Monetary), ]
head(rfm, 5)                                             # top 5 customers
barplot(rfm$Monetary, names.arg = rfm$Customer_ID, las = 2, cex.names = 0.4,
        col = "skyblue", main = "Total Monetary Value by Customer")
