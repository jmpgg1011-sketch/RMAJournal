# Question 5. Create frequency tables for NumWebPurchases and NumStorePurchases. Compare the two channels using suitable graphs and write two observations.
# Dataset: P1_superstore_customer_marketing.csv
# setwd("path/to/datasets")

data <- read.csv("P1_superstore_customer_marketing.csv")
table(data$NumWebPurchases)
table(data$NumStorePurchases)
mean(data$NumWebPurchases, na.rm = TRUE); mean(data$NumStorePurchases)
par(mfrow = c(1, 2))
barplot(table(data$NumWebPurchases), col = "skyblue", main = "Web Purchases")
barplot(table(data$NumStorePurchases), col = "orange", main = "Store Purchases")
par(mfrow = c(1, 1))
boxplot(data$NumWebPurchases, data$NumStorePurchases, names = c("Web", "Store"),
        col = c("skyblue", "orange"), main = "Web vs Store Purchases")
