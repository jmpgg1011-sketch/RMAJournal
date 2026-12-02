# Question 47. Calculate RFM scores and create customer segments using k-means clustering on scaled R, F and M values. Describe the resulting clusters.
# Dataset: P9_retail_transactions_rfm.csv
# setwd("path/to/datasets")

library(dplyr)
data <- read.csv("P9_retail_transactions_rfm.csv")
data$Transaction_Date <- as.Date(data$Transaction_Date)
ref <- as.Date("2025-12-01")
rfm <- data %>% group_by(Customer_ID) %>%
  summarise(Recency = as.numeric(ref - max(Transaction_Date)),
            Frequency = n(), Monetary = sum(Amount))
set.seed(123)
km <- kmeans(scale(rfm[, 2:4]), centers = 3, nstart = 25)
rfm$Cluster <- km$cluster
aggregate(cbind(Recency, Frequency, Monetary) ~ Cluster, data = rfm, FUN = mean)
table(rfm$Cluster)
plot(rfm$Frequency, rfm$Monetary, col = rfm$Cluster, pch = 19, main = "RFM Clusters")
