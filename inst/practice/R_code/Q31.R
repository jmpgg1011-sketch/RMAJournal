# Question 31. Summarise total revenue and unique purchasing customers by cohort and period. Reshape the summary into a wide cohort matrix and plot it as a heatmap.
# Dataset: P6_cohort_transactions.csv
# setwd("path/to/datasets")

library(dplyr)
data <- read.csv("P6_cohort_transactions.csv")
data$Order_Date  <- as.Date(data$Order_Date)
data$Order_Month <- format(data$Order_Date, "%Y-%m")
data$M <- as.numeric(format(data$Order_Date, "%Y")) * 12 + as.numeric(format(data$Order_Date, "%m"))
data <- data %>% group_by(Customer_ID) %>%
  mutate(Cohort = min(Order_Month), Period = M - min(M)) %>% ungroup()   # Period = months since first buy
library(tidyr); library(ggplot2)
summ <- data %>% group_by(Cohort, Period) %>%
  summarise(Revenue = sum(Revenue), Customers = n_distinct(Customer_ID))
wide <- summ %>% pivot_wider(id_cols = Cohort, names_from = Period, values_from = Revenue)
wide                                                    # cohort matrix
ggplot(summ, aes(Period, Cohort, fill = Revenue)) + geom_tile() +
  scale_fill_gradient(low = "white", high = "purple") + labs(title = "Cohort Revenue Matrix")
