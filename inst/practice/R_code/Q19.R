# Question 19. Compare average spending under Standard and Personalized strategies using a one-sided independent t-test. State hypotheses, test statistic, p-value and decision.
# Dataset: P4_standard_personalized_spending.csv
# setwd("path/to/datasets")

data <- read.csv("P4_standard_personalized_spending.csv")
# H0: mean(Personalized) <= mean(Standard)    H1: mean(Personalized) > mean(Standard)
tapply(data$Spending, data$Strategy, mean)
t.test(Spending ~ Strategy, data = data, alternative = "greater")   # Personalized is 1st (alphabetical)
