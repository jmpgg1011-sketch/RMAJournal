# Question 21. Estimate the power of a one-sided two-sample t-test for the observed difference in means. Estimate the sample size per group required for 80% power.
# Dataset: P4_standard_personalized_spending.csv
# setwd("path/to/datasets")

library(pwr)
data <- read.csv("P4_standard_personalized_spending.csv")
m <- tapply(data$Spending, data$Strategy, mean)
d <- (m["Personalized"] - m["Standard"]) / sd(data$Spending)
d
pwr.t.test(n = 60, d = d, sig.level = 0.05, alternative = "greater")     # power now
pwr.t.test(d = d, power = 0.80, sig.level = 0.05, alternative = "greater")  # n for 80%
