# Question 41. Calculate the frequency of each product and visualize the top five products. Identify two products that could be promoted together using association results.
# Dataset: P8_market_basket_transactions.csv
# setwd("path/to/datasets")

library(arules)
data <- read.csv("P8_market_basket_transactions.csv")
freq <- sort(table(data$Item), decreasing = TRUE)
freq
barplot(head(freq, 5), col = "skyblue", main = "Top 5 Products")
trans <- as(split(data$Item, data$Transaction_ID), "transactions")
rules <- apriori(trans, parameter = list(supp = 0.05, conf = 0.4, minlen = 2, maxlen = 2), control = list(verbose = FALSE))
inspect(head(sort(rules, by = "lift"), 3))
