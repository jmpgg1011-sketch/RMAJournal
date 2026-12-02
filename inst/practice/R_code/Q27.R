# Question 27. Compare cohort-level Average_Order_Value, Purchase_Frequency and Customer_Lifespan_Years. Calculate estimated CLV for each cohort and identify the most valuable cohort.
# Dataset: P5_cohort_clv.csv
# setwd("path/to/datasets")

data <- read.csv("P5_cohort_clv.csv")
data$Est_CLV <- data$Average_Order_Value * data$Purchase_Frequency * data$Customer_Lifespan_Years
data[, c("Cohort", "Average_Order_Value", "Purchase_Frequency", "Customer_Lifespan_Years", "Est_CLV")]
data[which.max(data$Est_CLV), "Cohort"]                  # most valuable cohort
