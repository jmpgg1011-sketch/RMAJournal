# Question 12. Compare purchase conversion rates between No_Discount and Discount_15 groups. Present a summary table and a suitable visualization.
# Dataset: P3_ecommerce_discount_experiment.csv
# setwd("path/to/datasets")

data <- read.csv("P3_ecommerce_discount_experiment.csv")
table(data$Group, data$Purchased)
rate <- tapply(data$Purchased, data$Group, mean) * 100
rate                                                  # conversion rate %
barplot(rate, col = c("orange", "grey"), main = "Conversion Rate (%)")
