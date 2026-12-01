# Q5. RFM Analysis for Customer Segmentation (20 Marks)
# Dataset: 05_retail_transactions.csv
# setwd("C:/path/to/Datasets")

# ---- Task 1: Import, convert dates, check data quality (3) ----
library(dplyr)
data <- read.csv("05_retail_transactions.csv")
data$Purchase_Date <- as.Date(data$Purchase_Date)
str(data)
colSums(is.na(data))
sum(duplicated(data$Transaction_ID))
summary(data)

# ---- Task 2: Recency, Frequency, Monetary (5) ----
ref <- as.Date("2026-01-01")
rfm <- data %>% group_by(Customer_ID) %>%
  summarise(Recency   = as.numeric(ref - max(Purchase_Date)),
            Frequency = n(),
            Monetary  = sum(Amount))
head(rfm)

# ---- Task 3: RFM scores 1 to 5 (4) ----
rfm$R_Score <- ntile(-rfm$Recency, 5)     # minus: recent customers get 5
rfm$F_Score <- ntile(rfm$Frequency, 5)
rfm$M_Score <- ntile(rfm$Monetary, 5)
rfm$Total   <- rfm$R_Score + rfm$F_Score + rfm$M_Score
rfm$Segment <- ifelse(rfm$Total >= 12, "Champions",
               ifelse(rfm$Total >= 9,  "Loyal",
               ifelse(rfm$Total >= 6,  "At Risk", "Lost")))
table(rfm$Segment)
aggregate(cbind(Recency, Frequency, Monetary) ~ Segment, data = rfm, FUN = mean)

# ---- Task 4: Plots (3) ----
hist(rfm$Recency, col = "skyblue", main = "Recency")
hist(rfm$Monetary, col = "orange", main = "Monetary")
barplot(table(rfm$Segment), col = "green", main = "Customers per Segment")
