# Question 23. Calculate discounted customer value using Annual_Margin and a 10% annual discount rate. Compare discounted CLV with Acquisition_Cost and identify profitable customers.
# Dataset: P5_customer_clv.csv
# setwd("path/to/datasets")

data <- read.csv("P5_customer_clv.csv")
r <- 0.10
data$Discounted_CLV <- data$Annual_Margin * (1 - (1 + r)^(-data$Customer_Lifespan_Years)) / r
data$Profit <- data$Discounted_CLV - data$Acquisition_Cost
head(data[, c("Customer_ID", "Discounted_CLV", "Acquisition_Cost", "Profit")])
table(Profitable = data$Profit > 0)
