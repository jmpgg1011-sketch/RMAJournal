# Question 48. Calculate each customer's total spending and number of transactions. Classify customers into High, Medium and Low monetary-value groups and visualize the result.
# Dataset: P9_retail_transactions_rfm.csv
# setwd("path/to/datasets")

library(dplyr)
data <- read.csv("P9_retail_transactions_rfm.csv")
data$Transaction_Date <- as.Date(data$Transaction_Date)
ref <- as.Date("2025-12-01")
rfm <- data %>% group_by(Customer_ID) %>%
  summarise(Recency = as.numeric(ref - max(Transaction_Date)),
            Frequency = n(), Monetary = sum(Amount))
rfm$Value <- cut(rfm$Monetary, quantile(rfm$Monetary, c(0, 1/3, 2/3, 1)),
                 labels = c("Low", "Medium", "High"), include.lowest = TRUE)
table(rfm$Value)
aggregate(cbind(Frequency, Monetary) ~ Value, data = rfm, FUN = mean)
barplot(table(rfm$Value), col = c("red", "orange", "green"), main = "Customer Value Groups")
