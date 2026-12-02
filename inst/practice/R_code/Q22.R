# Question 22. Calculate simple CLV as Average_Purchase_Value × Purchase_Frequency_Year × Customer_Lifespan_Years. Rank the top five customers and explain the business meaning.
# Dataset: P5_customer_clv.csv
# setwd("path/to/datasets")

data <- read.csv("P5_customer_clv.csv")
data$Simple_CLV <- data$Average_Purchase_Value * data$Purchase_Frequency_Year * data$Customer_Lifespan_Years
top5 <- head(data[order(-data$Simple_CLV), ], 5)
top5[, c("Customer_ID", "Average_Purchase_Value", "Purchase_Frequency_Year", "Customer_Lifespan_Years", "Simple_CLV")]
