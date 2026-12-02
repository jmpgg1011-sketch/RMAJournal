# Question 13. Formulate null and alternative hypotheses for the effect of a 15% discount on purchase conversion. Conduct an appropriate two-proportion test at the 5% significance level and interpret the p-value.
# Dataset: P3_ecommerce_discount_experiment.csv
# setwd("path/to/datasets")

data <- read.csv("P3_ecommerce_discount_experiment.csv")
# H0: conversion(Discount_15) = conversion(No_Discount)
# H1: conversion(Discount_15) != conversion(No_Discount)
buyers <- tapply(data$Purchased, data$Group, sum)
n      <- table(data$Group)
buyers; n
prop.test(buyers, n, correct = FALSE)
