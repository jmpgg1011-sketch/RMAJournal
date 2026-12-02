# Question 16. Calculate group-wise means and standard deviations, examine normality and variance assumptions, conduct an independent two-sample t-test at 5%, and report the conclusion.
# Dataset: P4_control_treatment_spending.csv
# setwd("path/to/datasets")

data <- read.csv("P4_control_treatment_spending.csv")
tapply(data$Spending, data$Group, mean)
tapply(data$Spending, data$Group, sd)
shapiro.test(data$Spending[data$Group == "Control"])     # normality
shapiro.test(data$Spending[data$Group == "Treatment"])
var.test(Spending ~ Group, data = data)                  # equal variance?
t.test(Spending ~ Group, data = data, var.equal = TRUE)
