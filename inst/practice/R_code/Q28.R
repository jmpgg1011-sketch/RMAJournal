# Question 28. Derive acquisition-month cohorts and calculate the number of active customers in each cohort by month since acquisition. Create a cohort retention heatmap.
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
active <- data %>% group_by(Cohort, Period) %>% summarise(Customers = n_distinct(Customer_ID))
head(active)
ggplot(active, aes(Period, Cohort, fill = Customers)) + geom_tile() +
  geom_text(aes(label = Customers), size = 3) + scale_fill_gradient(low = "white", high = "steelblue") +
  labs(title = "Active Customers by Cohort", x = "Months since acquisition")
