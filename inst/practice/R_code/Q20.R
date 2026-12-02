# Question 20. Construct a 95% confidence interval for the difference in mean spending between Personalized and Standard strategies. Interpret the interval in context.
# Dataset: P4_standard_personalized_spending.csv
# setwd("path/to/datasets")

data <- read.csv("P4_standard_personalized_spending.csv")
test <- t.test(Spending ~ Strategy, data = data)
tapply(data$Spending, data$Strategy, mean)
test$conf.int                                            # 95% CI for Personalized - Standard
