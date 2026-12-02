# Question 10. Examine the relationship between Advertising_Expenditure and Sales using a scatter plot and correlation analysis. Compare products using Sales and Customer_Count.
# Dataset: P2_product_performance.csv
# setwd("path/to/datasets")

data <- read.csv("P2_product_performance.csv")
plot(data$Advertising_Expenditure, data$Sales, pch = 19, col = "blue",
     xlab = "Advertising", ylab = "Sales", main = "Advertising vs Sales")
abline(lm(Sales ~ Advertising_Expenditure, data = data), col = "red")
cor.test(data$Advertising_Expenditure, data$Sales)
data[order(-data$Sales), c("Product", "Sales", "Customer_Count")]
barplot(data$Sales, names.arg = data$Product, las = 2, col = "skyblue", main = "Sales by Product")
