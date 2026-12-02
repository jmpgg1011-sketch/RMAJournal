# Question 29. Calculate monthly revenue for each acquisition cohort and create a cohort revenue heatmap using ggplot2. Identify the strongest cohort-period combination.
# Dataset: P6_cohort_transactions.csv
# setwd("path/to/datasets")

library(dplyr)
data <- read.csv("P6_cohort_transactions.csv")
data$Order_Date  <- as.Date(data$Order_Date)
data$Order_Month <- format(data$Order_Date, "%Y-%m")
data$M <- as.numeric(format(data$Order_Date, "%Y")) * 12 + as.numeric(format(data$Order_Date, "%m"))
data <- data %>% group_by(Customer_ID) %>%
  mutate(Cohort = min(Order_Month), Period = M - min(M)) %>% ungroup()   # Period = months since first buy
library(ggplot2)
rev <- data %>% group_by(Cohort, Period) %>% summarise(Revenue = sum(Revenue))
rev[which.max(rev$Revenue), ]                             # strongest overall (month 0 = first purchase)
repeat_rev <- rev[rev$Period > 0, ]
repeat_rev[which.max(repeat_rev$Revenue), ]               # strongest repeat month
ggplot(rev, aes(Period, Cohort, fill = Revenue)) + geom_tile() +
  geom_text(aes(label = round(Revenue)), size = 2.5) + scale_fill_gradient(low = "white", high = "darkgreen") +
  labs(title = "Cohort Revenue Heatmap", x = "Months since acquisition")
