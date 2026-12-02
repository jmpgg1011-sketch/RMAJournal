# Question 40. Identify frequent itemsets and generate association rules with minimum support 0.20 and confidence 0.50. Display the top five rules ranked by lift.
# Dataset: P8_market_basket_transactions.csv
# setwd("path/to/datasets")

library(arules)
data  <- read.csv("P8_market_basket_transactions.csv")
trans <- as(split(data$Item, data$Transaction_ID), "transactions")
items <- apriori(trans, parameter = list(supp = 0.20, target = "frequent itemsets"), control = list(verbose = FALSE))
inspect(sort(items, by = "support"))
rules <- apriori(trans, parameter = list(supp = 0.20, conf = 0.50, minlen = 2), control = list(verbose = FALSE))
inspect(head(sort(rules, by = "lift"), 5))
