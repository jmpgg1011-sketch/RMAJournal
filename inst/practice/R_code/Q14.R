# Question 14. Compare click-through and subscription rates between Standard and Personalized advertisements. Summarise the results and plot both rates.
# Dataset: P3_mobile_app_ad_experiment.csv
# setwd("path/to/datasets")

data <- read.csv("P3_mobile_app_ad_experiment.csv")
ctr <- tapply(data$Clicked, data$Ad_Type, mean) * 100
sub <- tapply(data$Subscribed, data$Ad_Type, mean) * 100
rbind(CTR = ctr, Subscription = sub)
barplot(rbind(ctr, sub), beside = TRUE, col = c("skyblue", "orange"),
        legend.text = c("CTR %", "Subscription %"), main = "Standard vs Personalized Ads")
