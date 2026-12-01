# Q6. RFM Analysis with K-Means Clustering (20 Marks)
# Dataset: 06_customer_transactions.csv
# setwd("C:/path/to/Datasets")

# ---- Task 1: Prepare data and calculate RFM (4) ----
library(dplyr)
data <- read.csv("06_customer_transactions.csv")
data$Date <- as.Date(data$Date)
ref <- as.Date("2025-11-01")
rfm <- data %>% group_by(Customer_ID) %>%
  summarise(Recency   = as.numeric(ref - max(Date)),
            Frequency = n(),
            Monetary  = sum(Purchase_Amount))
head(rfm)

# ---- Task 2: Standardise and apply K-means (k = 3) (5) ----
scaled <- scale(rfm[, 2:4])
set.seed(123)
km <- kmeans(scaled, centers = 3, nstart = 25)
km$size
rfm$Cluster <- km$cluster

# ---- Task 3: RFM characteristics of each cluster (4) ----
aggregate(cbind(Recency, Frequency, Monetary) ~ Cluster, data = rfm, FUN = mean)

# ---- Task 4: Visualise the segments (3) ----
plot(rfm$Frequency, rfm$Monetary, col = rfm$Cluster, pch = 19,
     xlab = "Frequency", ylab = "Monetary", main = "Customer Clusters")
legend("topleft", legend = 1:3, col = 1:3, pch = 19)
plot(rfm$Recency, rfm$Monetary, col = rfm$Cluster, pch = 19,
     xlab = "Recency", ylab = "Monetary", main = "Recency vs Monetary")
