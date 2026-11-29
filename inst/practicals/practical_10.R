# RMAJournal - Practical 10: A/B Testing for Marketing Campaigns
# Run line by line in RStudio.

# Aim:  To design and implement an A/B test using randomized assignment, calculate key marketing performance metrics, conduct statistical analysis in R, and recommend an appropriate marketing strategy based on the results.
# a. Explain the purpose of A/B testing in marketing.
# b. Design a controlled experiment using randomized assignment.
# c. Calculate conversion rates, click-through rates, and revenue per customer.
# d. Formulate and test hypotheses using appropriate statistical methods.
# e. Calculate confidence intervals and interpret p-values.
# f. Make data-driven recommendations for improving marketing campaigns.
# Dataset used:
# 1. Simulated email campaign data – 2,000 customers randomly assigned to Group A (existing campaign) and Group B (10% discount campaign) (created in R)
# Business Scenario: A retail company wants to evaluate whether offering a 10% discount in an email campaign improves customer conversion. Group A (Control) receives the existing email campaign and Group B (Treatment) receives the email campaign with a 10% discount. Sample size = 1,000 customers per group, primary metric = conversion rate, secondary metrics = CTR and revenue per customer, significance level = 5%.
# • Conversion Rate = Number of Conversions / Number of Customers Exposed × 100
# • CTR = Number of Clicks / Number of Messages Delivered × 100
# • Revenue per Customer = Total Revenue / Number of Customers Assigned
# • Relative Improvement = (Metric_B − Metric_A) / Metric_A × 100
# • Hypotheses: H0: pA = pB  vs  H1: pA ≠ pB, α = 0.05. Reject H0 if p-value < 0.05.
# Step 0- Install and Load the Package
if (!require("ggplot2")) install.packages("ggplot2")
library(ggplot2)
# Step 1- Create the Dataset
set.seed(123)
n <- 2000
group <- sample(rep(c("A", "B"), each = n / 2))
click_probability <- ifelse(group == "A", 0.20, 0.24)
clicked <- rbinom(
  n,
  size = 1,
  prob = click_probability
)
conversion_probability <- ifelse(
  group == "A", 0.08, 0.10
)
converted <- rbinom(
  n,
  size = 1,
  prob = conversion_probability
)
revenue <- ifelse(
  converted == 1,
  rgamma(n, shape = 5, scale = 200),
  0
)
marketing_data <- data.frame(
  CustomerID = 1:n,
  Group = group,
  Clicked = clicked,
  Converted = converted,
  Revenue = round(revenue, 2)
)
head(marketing_data)
table(marketing_data$Group)
str(marketing_data)
# Interpretation:  The dataset contains 2,000 customers with 5 variables (CustomerID, Group, Clicked, Converted, Revenue).
# Step 2- Calculate Marketing Metrics
group_metrics <- do.call(
  rbind,
  lapply(split(marketing_data, marketing_data$Group),
         function(d) {
           data.frame(
             Customers = nrow(d),
             Clicks = sum(d$Clicked),
             Conversions = sum(d$Converted),
             CTR = mean(d$Clicked) * 100,
             Conversion_Rate = mean(d$Converted) * 100,
             Total_Revenue = sum(d$Revenue),
             Revenue_Per_Customer = mean(d$Revenue)
           )
         })
)
group_metrics$Group <- rownames(group_metrics)
rownames(group_metrics) <- NULL
group_metrics <- group_metrics[
  , c("Group", "Customers", "Clicks", "Conversions",
      "CTR", "Conversion_Rate", "Total_Revenue",
      "Revenue_Per_Customer")
]
print(group_metrics, digits = 6)
# Interpretation:  Group A: 203 clicks (CTR 20.3%), 87 conversions (conversion rate 8.7%), total revenue 83,616.7 and revenue per customer 83.62.
# Step 3- Visualise the Results
# A.  Conversion Rate Comparison
conversion_plot_data <- aggregate(
  Converted ~ Group,
  data = marketing_data,
  FUN = mean
)
conversion_plot_data$Conversion_Rate <-
  conversion_plot_data$Converted * 100
conversion_plot_data
ggplot(conversion_plot_data,
       aes(x = Group, y = Conversion_Rate,
           fill = Group)) +
  geom_col(width = 0.6) +
  labs(
    title = "Conversion Rate by Campaign",
    x = "Campaign Group",
    y = "Conversion Rate (%)"
  ) +
  theme_minimal() +
  theme(legend.position = "none")
# Q. Identify which group has the higher observed conversion rate.
# Ans.  In this sample Group A has the slightly higher observed conversion rate (8.7%) compared with Group B (8.6%).
# B.  Revenue per Customer Comparison
ggplot(marketing_data,
       aes(x = Group, y = Revenue, fill = Group)) +
  geom_boxplot(outlier.alpha = 0.4) +
  labs(
    title = "Customer Revenue by Campaign",
    x = "Campaign Group",
    y = "Revenue per Customer"
  ) +
  theme_minimal() +
  theme(legend.position = "none")
# Interpretation:  Both boxplots have their box and median at 0 because more than 90% of customers did not purchase, and the purchasers appear as points (outliers) up to about 2,500.
# Step 4- Test the Difference in Conversion Rates
# Hypotheses:  H0: pA = pB   vs   H1: pA ≠ pB  (two-sided test, α = 0.05)
conversions <- tapply(
  marketing_data$Converted,
  marketing_data$Group,
  sum
)
customers <- table(marketing_data$Group)
conversion_test <- prop.test(
  x = conversions[c("A", "B")],
  n = as.numeric(customers[c("A", "B")]),
  correct = FALSE
)
print(conversion_test)
# Interpretation:  X-squared = 0.0063, df = 1, p-value = 0.9366.
# Step 5- Calculate the Conversion Rate Difference and Confidence Interval
p_A <- mean(
  marketing_data$Converted[marketing_data$Group == "A"]
)
p_B <- mean(
  marketing_data$Converted[marketing_data$Group == "B"]
)
difference <- p_B - p_A
cat("Conversion rate in A:", round(100 * p_A, 2), "%\n")
cat("Conversion rate in B:", round(100 * p_B, 2), "%\n")
cat("Absolute difference:",
    round(100 * difference, 2), "percentage points\n")
ci_conversion <- prop.test(
  x = conversions[c("B", "A")],
  n = as.numeric(customers[c("B", "A")]),
  correct = FALSE
)$conf.int
cat("95% CI for the difference (B - A):\n")
print(round(100 * ci_conversion, 2))
cat("Values are in percentage points.\n")
# Interpretation:  The absolute difference (B − A) is −0.1 percentage points.
# Step 6- Compare Click-Through Rates
clicks <- tapply(
  marketing_data$Clicked,
  marketing_data$Group,
  sum
)
ctr_test <- prop.test(
  x = clicks[c("A", "B")],
  n = as.numeric(customers[c("A", "B")]),
  correct = FALSE
)
print(ctr_test)
ctr_A <- mean(
  marketing_data$Clicked[marketing_data$Group == "A"]
)
ctr_B <- mean(
  marketing_data$Clicked[marketing_data$Group == "B"]
)
cat("CTR in A:", round(100 * ctr_A, 2), "%\n")
cat("CTR in B:", round(100 * ctr_B, 2), "%\n")
cat("Absolute CTR difference:",
    round(100 * (ctr_B - ctr_A), 2),
    "percentage points\n")
# Interpretation:  CTR in A = 20.3% and in B = 23.4%, an absolute increase of 3.1 percentage points.
# Step 7- Compare Revenue per Customer
# Hypotheses:  H0: µA = µB   vs   H1: µA ≠ µB  (Welch two-sample t-test)
revenue_A <- marketing_data$Revenue[
  marketing_data$Group == "A"
]
revenue_B <- marketing_data$Revenue[
  marketing_data$Group == "B"
]
revenue_test <- t.test(
  revenue_B,
  revenue_A,
  alternative = "two.sided",
  conf.level = 0.95
)
print(revenue_test)
cat("Mean revenue per customer in A:",
    round(mean(revenue_A), 2), "\n")
cat("Mean revenue per customer in B:",
    round(mean(revenue_B), 2), "\n")
cat("Estimated difference (B - A):",
    round(mean(revenue_B) - mean(revenue_A), 2), "\n")
# Interpretation:  Mean revenue per customer is 83.62 in A and 90.04 in B, an estimated difference of 6.43.
# Step 8- Calculate Relative Improvement
relative_conversion_improvement <-
  (p_B - p_A) / p_A * 100
relative_ctr_improvement <-
  (ctr_B - ctr_A) / ctr_A * 100
mean_revenue_A <- mean(revenue_A)
mean_revenue_B <- mean(revenue_B)
relative_revenue_improvement <-
  (mean_revenue_B - mean_revenue_A) /
  mean_revenue_A * 100
cat("Relative conversion improvement:",
    round(relative_conversion_improvement, 2), "%\n")
cat("Relative CTR improvement:",
    round(relative_ctr_improvement, 2), "%\n")
cat("Relative revenue improvement:",
    round(relative_revenue_improvement, 2), "%\n")
# Interpretation:  Relative conversion improvement = −1.15% (B is slightly lower than A), relative CTR improvement = +15.27%, and relative revenue improvement = +7.69%.
# Step 9- Marketing Recommendation
# • Primary metric (conversion): no significant difference (p = 0.937), so the 10% discount did not improve purchases.
# • Secondary metrics: CTR rose by 3.1 points (p = 0.093) and revenue per customer by 6.43 (p = 0.646), both not significant.
# • Cost consideration: since the discount reduces margin without a proven increase in conversion, the company should continue with the existing campaign (Group A) for now.
# • Next step: run a larger test or a different offer (e.g. free shipping, better subject line) and measure profit per customer, because the discount email attracts clicks but does not convert them.
# Conclusion:
# An A/B test with 1,000 randomly assigned customers per group was carried out in R. Group B (10% discount) had a higher CTR (23.4% vs 20.3%) and higher revenue per customer (90.04 vs 83.62), but a similar conversion rate (8.6% vs 8.7%). The two-proportion test (p = 0.937), CTR test (p = 0.093) and Welch t-test (p = 0.646) showed no statistically significant differences at the 5% level. Therefore the discount campaign is not recommended based on this experiment; the existing campaign should be retained and new variations tested.
