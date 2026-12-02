# Question 26. Calculate CLV per customer for each cohort using Revenue, Cost and Customer_Count. Compare cohorts and visualize CLV using a bar chart.
# Dataset: P5_cohort_clv.csv
# setwd("path/to/datasets")

data <- read.csv("P5_cohort_clv.csv")
data$CLV_per_Customer <- (data$Revenue - data$Cost) / data$Customer_Count
data[, c("Cohort", "Customer_Count", "Revenue", "Cost", "CLV_per_Customer")]
barplot(data$CLV_per_Customer, names.arg = data$Cohort, col = "skyblue", main = "CLV per Customer by Cohort")
