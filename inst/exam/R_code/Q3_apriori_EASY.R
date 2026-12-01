# Q3. Market Basket Analysis Using Apriori (20 Marks)
# Dataset: 03_transactions.csv
# setwd("C:/path/to/Datasets")

# ---- Task 1: Import and convert to transactions (4) ----
library(arules)
library(arulesViz)
data <- read.csv("03_transactions.csv")
head(data)
trans <- as(split(data$Product, data$Transaction_ID), "transactions")
summary(trans)

# ---- Task 2: Apriori with support 0.02 and confidence 0.30 (5) ----
rules <- apriori(trans, parameter = list(supp = 0.02, conf = 0.30, minlen = 2))
rules

# ---- Task 3: Five strongest rules by lift (4) ----
top5 <- head(sort(rules, by = "lift"), 5)
inspect(top5)

# ---- Task 4: Visualise the rules (3) ----
itemFrequencyPlot(trans, topN = 10, col = "skyblue")
plot(top5, method = "graph")
