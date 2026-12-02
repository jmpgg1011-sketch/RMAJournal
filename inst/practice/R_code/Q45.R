# Question 45. Assign R, F and M scores from 1 to 5 using quantiles. Combine the scores and identify Champions and At-Risk customers.
# Dataset: P9_retail_transactions_rfm.csv
# setwd("path/to/datasets")

library(dplyr)
data <- read.csv("P9_retail_transactions_rfm.csv")
data$Transaction_Date <- as.Date(data$Transaction_Date)
ref <- as.Date("2025-12-01")
rfm <- data %>% group_by(Customer_ID) %>%
  summarise(Recency = as.numeric(ref - max(Transaction_Date)),
            Frequency = n(), Monetary = sum(Amount))
rfm$R <- ntile(-rfm$Recency, 5)
rfm$F <- ntile(rfm$Frequency, 5)
rfm$M <- ntile(rfm$Monetary, 5)
rfm$RFM <- paste0(rfm$R, rfm$F, rfm$M)
rfm$Segment <- ifelse(rfm$R >= 4 & rfm$F >= 4 & rfm$M >= 4, "Champion",
               ifelse(rfm$R <= 2 & rfm$F >= 3, "At Risk", "Other"))
table(rfm$Segment)
head(rfm[rfm$Segment == "Champion", ])
