# Question 11. Compare customer count, average Spending and average Purchase_Frequency across Segment groups. Create at least two visualizations and recommend a priority segment.
# Dataset: P2_customer_segments.csv
# setwd("path/to/datasets")

library(dplyr)
data <- read.csv("P2_customer_segments.csv")
data %>% group_by(Segment) %>%
  summarise(Customers = n(), Avg_Spending = mean(Spending),
            Avg_Frequency = mean(Purchase_Frequency)) %>% arrange(desc(Avg_Spending))
barplot(tapply(data$Spending, data$Segment, mean), col = "skyblue", main = "Average Spending")
boxplot(Purchase_Frequency ~ Segment, data = data, col = "orange", main = "Purchase Frequency")
