# Question 6. Create a monthly sales line chart and a histogram of Sales. Identify the months with the highest and lowest sales and interpret the distribution.
# Dataset: P2_monthly_sales_advertising.csv
# setwd("path/to/datasets")

data <- read.csv("P2_monthly_sales_advertising.csv")
plot(data$Sales, type = "o", col = "blue", xaxt = "n", xlab = "", ylab = "Sales", main = "Monthly Sales")
axis(1, at = 1:nrow(data), labels = data$Month, las = 2, cex.axis = 0.7)
hist(data$Sales, col = "skyblue", main = "Histogram of Sales")
data[which.max(data$Sales), ]                         # highest month
data[which.min(data$Sales), ]                         # lowest month
summary(data$Sales)
