# Question 39. Create a transaction matrix and apply association-rule analysis. Report support, confidence and lift for Bread → Milk and interpret the rule.
# Dataset: P8_market_basket_transactions.csv
# setwd("path/to/datasets")

library(arules)
data  <- read.csv("P8_market_basket_transactions.csv")
trans <- as(split(data$Item, data$Transaction_ID), "transactions")
m <- as(trans, "matrix")                                  # TRUE/FALSE transaction matrix
support    <- mean(m[, "Bread"] & m[, "Milk"])
confidence <- support / mean(m[, "Bread"])
lift       <- confidence / mean(m[, "Milk"])
round(c(Support = support, Confidence = confidence, Lift = lift), 3)
