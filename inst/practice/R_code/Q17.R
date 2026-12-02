# Question 17. Calculate the pooled standard deviation and Cohen's d for the Control and Treatment groups. Use the pwr package to estimate the sample size per group for 80% power at alpha = 0.05.
# Dataset: P4_control_treatment_spending.csv
# setwd("path/to/datasets")

library(pwr)
data <- read.csv("P4_control_treatment_spending.csv")
m <- tapply(data$Spending, data$Group, mean)
s <- tapply(data$Spending, data$Group, sd)
n <- table(data$Group)
pooled_sd <- sqrt(((n[1] - 1) * s[1]^2 + (n[2] - 1) * s[2]^2) / (n[1] + n[2] - 2))
d <- (m["Treatment"] - m["Control"]) / pooled_sd
pooled_sd; d                                             # Cohen's d
pwr.t.test(d = d, power = 0.80, sig.level = 0.05)        # n per group
