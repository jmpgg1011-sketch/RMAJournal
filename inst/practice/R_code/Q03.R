# Question 3. Calculate total spending on wines, fruits, meat, fish, sweets and gold products. Rank the product groups and create a suitable visualization.
# Dataset: P1_superstore_customer_marketing.csv
# setwd("path/to/datasets")

data <- read.csv("P1_superstore_customer_marketing.csv")
total <- colSums(data[, c("MntWines", "MntFruits", "MntMeatProducts", "MntFishProducts", "MntSweetProducts", "MntGoldProds")], na.rm = TRUE)
total <- sort(total, decreasing = TRUE)
total                                                  # ranked
barplot(total, col = "skyblue", las = 2, cex.names = 0.7, main = "Total Spending by Product")
