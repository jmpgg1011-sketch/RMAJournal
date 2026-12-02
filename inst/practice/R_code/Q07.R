# Question 7. Create a bar chart of total Sales by Category and a second chart showing the number of distinct orders by category. Identify the strongest and weakest categories and recommend a marketing action.
# Dataset: P2_category_sales.csv
# setwd("path/to/datasets")

data <- read.csv("P2_category_sales.csv")
sales <- sort(tapply(data$Sales, data$Category, sum), decreasing = TRUE)
sales
orders <- table(unique(data[, c("Order_ID", "Category")])$Category)   # distinct orders
orders
par(mfrow = c(1, 2))
barplot(sales, col = "skyblue", las = 2, cex.names = 0.7, main = "Total Sales")
barplot(orders, col = "orange", las = 2, cex.names = 0.7, main = "Distinct Orders")
par(mfrow = c(1, 1))
