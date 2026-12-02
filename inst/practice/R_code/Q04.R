# Question 4. Group customers by Marital_Status. Calculate customer count, average Income and average total product spending. Present and interpret the summary.
# Dataset: P1_superstore_customer_marketing.csv
# setwd("path/to/datasets")

library(dplyr)
data <- read.csv("P1_superstore_customer_marketing.csv")
data$Total_Spend <- rowSums(data[, c("MntWines", "MntFruits", "MntMeatProducts", "MntFishProducts", "MntSweetProducts", "MntGoldProds")], na.rm = TRUE)
data %>% group_by(Marital_Status) %>%
  summarise(Customers = n(), Avg_Income = mean(Income, na.rm = TRUE),
            Avg_Spend = mean(Total_Spend)) %>% arrange(desc(Avg_Spend))
