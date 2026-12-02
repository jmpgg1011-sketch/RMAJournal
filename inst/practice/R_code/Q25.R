# Question 25. Calculate the CLV:CAC ratio for each customer using Acquisition_Cost. Classify customers into Low, Moderate and High value groups and plot the group counts.
# Dataset: P5_customer_clv.csv
# setwd("path/to/datasets")

data <- read.csv("P5_customer_clv.csv")
data$CLV_CAC <- data$CLV / data$Acquisition_Cost
data$Value_Group <- cut(data$CLV_CAC, breaks = c(-Inf, 1, 3, Inf), labels = c("Low", "Moderate", "High"))
table(data$Value_Group)
barplot(table(data$Value_Group), col = c("red", "orange", "green"), main = "CLV:CAC Groups")
