# Question 8. Draw a histogram of customer Age and a scatter plot of Age against Spending. Calculate Pearson's correlation and interpret the direction and strength of the relationship.
# Dataset: P2_customer_age_spending.csv
# setwd("path/to/datasets")

data <- read.csv("P2_customer_age_spending.csv")
hist(data$Age, col = "skyblue", main = "Customer Age")
plot(data$Age, data$Spending, pch = 19, col = "blue", main = "Age vs Spending")
abline(lm(Spending ~ Age, data = data), col = "red", lwd = 2)
cor(data$Age, data$Spending)                          # Pearson r
cor.test(data$Age, data$Spending)
