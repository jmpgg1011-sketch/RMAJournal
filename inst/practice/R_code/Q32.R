# Question 32. Create a cohort analysis showing customer counts and total spending by acquisition month and follow-up month. Provide two marketing insights.
# Dataset: P6_cohort_transactions.csv
# setwd("path/to/datasets")

library(dplyr)
data <- read.csv("P6_cohort_transactions.csv")
data$Order_Date  <- as.Date(data$Order_Date)
data$Order_Month <- format(data$Order_Date, "%Y-%m")
data$M <- as.numeric(format(data$Order_Date, "%Y")) * 12 + as.numeric(format(data$Order_Date, "%m"))
data <- data %>% group_by(Customer_ID) %>%
  mutate(Cohort = min(Order_Month), Period = M - min(M)) %>% ungroup()   # Period = months since first buy
summ <- data %>% group_by(Cohort, Period) %>%
  summarise(Customers = n_distinct(Customer_ID), Spending = round(sum(Revenue)))
summ %>% filter(Period <= 3) %>% print(n = 30)
data %>% group_by(Cohort) %>% summarise(New_Customers = n_distinct(Customer_ID), Total_Spending = round(sum(Revenue)))
