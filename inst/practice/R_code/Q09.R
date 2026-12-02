# Question 9. Calculate conversion rate, sales-to-advertising ratio and cost per conversion for each Channel. Visualize channel performance and identify the most cost-efficient channel.
# Dataset: P2_campaign_channel_performance.csv
# setwd("path/to/datasets")

data <- read.csv("P2_campaign_channel_performance.csv")
data$Conversion_Rate     <- round(data$Conversions / data$Visitors * 100, 2)
data$Sales_to_Ad         <- round(data$Sales / data$Advertising_Cost, 2)
data$Cost_per_Conversion <- round(data$Advertising_Cost / data$Conversions, 2)
data
par(mfrow = c(1, 2))
barplot(data$Sales_to_Ad, names.arg = data$Channel, col = "green", las = 2, cex.names = 0.7, main = "Sales per 1 Ad Spend")
barplot(data$Cost_per_Conversion, names.arg = data$Channel, col = "red", las = 2, cex.names = 0.7, main = "Cost per Conversion")
par(mfrow = c(1, 1))
