# Question 15. Compare loan acceptance rates for Regular and Personalized offers. Create a contingency table and conduct a chi-square test. Explain how random assignment helps assess the offer effect.
# Dataset: P3_bank_loan_offer_experiment.csv
# setwd("path/to/datasets")

data <- read.csv("P3_bank_loan_offer_experiment.csv")
tab <- table(data$Offer_Type, data$Accepted)
tab                                                   # contingency table
prop.table(tab, 1) * 100                              # acceptance %
chisq.test(tab)
