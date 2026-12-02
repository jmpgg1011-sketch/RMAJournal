# Question 30. Calculate customer retention at 1, 2 and 3 months after acquisition. Compare retention across cohorts and interpret the pattern.
# Dataset: P6_cohort_transactions.csv
# setwd("path/to/datasets")

library(dplyr)
data <- read.csv("P6_cohort_transactions.csv")
data$Order_Date  <- as.Date(data$Order_Date)
data$Order_Month <- format(data$Order_Date, "%Y-%m")
data$M <- as.numeric(format(data$Order_Date, "%Y")) * 12 + as.numeric(format(data$Order_Date, "%m"))
data <- data %>% group_by(Customer_ID) %>%
  mutate(Cohort = min(Order_Month), Period = M - min(M)) %>% ungroup()   # Period = months since first buy
active <- data %>% group_by(Cohort, Period) %>% summarise(Customers = n_distinct(Customer_ID))
size   <- active %>% filter(Period == 0) %>% select(Cohort, Size = Customers)
ret    <- active %>% left_join(size, by = "Cohort") %>% mutate(Retention = round(Customers / Size * 100, 1))
ret %>% filter(Period %in% 1:3) %>% tidyr::pivot_wider(id_cols = Cohort, names_from = Period, values_from = Retention)
