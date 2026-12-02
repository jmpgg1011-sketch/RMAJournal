# Question 18. Conduct an independent t-test and calculate a 95% confidence interval and effect size. Explain statistical significance versus practical significance.
# Dataset: P4_control_treatment_spending.csv
# setwd("path/to/datasets")

data <- read.csv("P4_control_treatment_spending.csv")
test <- t.test(Spending ~ Group, data = data)
test
test$conf.int                                            # 95% CI (Control - Treatment)
m <- tapply(data$Spending, data$Group, mean)
d <- (m["Treatment"] - m["Control"]) / sd(data$Spending)  # simple effect size
d
