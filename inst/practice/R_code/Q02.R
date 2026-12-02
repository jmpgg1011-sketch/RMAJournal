# Question 2. Using dplyr, calculate mean, median and standard deviation of Income for each Education group. Display the result as a table and interpret the differences.
# Dataset: P1_superstore_customer_marketing.csv
# setwd("path/to/datasets")

library(dplyr)
data <- read.csv("P1_superstore_customer_marketing.csv")
data %>% group_by(Education) %>%
  summarise(Mean = mean(Income, na.rm = TRUE), Median = median(Income, na.rm = TRUE),
            SD = sd(Income, na.rm = TRUE), Customers = n()) %>% arrange(desc(Mean))
