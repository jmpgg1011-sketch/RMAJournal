# Q7. A/B Testing of Email Marketing Campaigns (20 Marks)
# Dataset: 07_ab_test.csv
# setwd("C:/path/to/Datasets")

# ---- Task 1: Import and inspect (3) ----
data <- read.csv("07_ab_test.csv")
str(data)
colSums(is.na(data))
table(data$Group)

# ---- Task 2: Conversion rate, CTR and revenue per customer (5) ----
tapply(data$Converted, data$Group, mean) * 100   # conversion rate %
tapply(data$Clicked,   data$Group, mean) * 100   # click-through rate %
tapply(data$Revenue,   data$Group, mean)         # revenue per customer

# ---- Task 3: Two-proportion test (4) ----
conv <- tapply(data$Converted, data$Group, sum)
n    <- table(data$Group)
conv
prop.test(conv, n, correct = FALSE)

# ---- Task 4: Difference and 95% confidence interval (4) ----
rate <- conv / n
rate["B"] - rate["A"]                               # difference (B - A)
prop.test(rev(conv), rev(n), correct = FALSE)$conf.int   # 95% CI for B - A
