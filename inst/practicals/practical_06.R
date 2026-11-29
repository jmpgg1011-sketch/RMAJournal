# RMAJournal - Practical 6: Apply CLV Analysis and Cohort Analysis in Marketing Analytics
# Run line by line in RStudio.

# Aim:  Apply Customer Lifetime Value (CLV) analysis and cohort analysis on customer transaction data in R to understand customer value, retention and revenue patterns over time.
# a. Calculate Average Purchase Value, Purchase Frequency and CLV for each customer.
# b. Group customers into cohorts based on their acquisition month and calculate cohort revenue.
# c. Build a cohort summary of number of customers and revenue by months since acquisition.
# d. Visualize cohort retention and cohort revenue using heatmaps.
# Dataset used:
# 1. Sample customer transaction data (created in R)
# 2. Simulated cohort transaction data – 10 customers, 5 transactions each (created in R)
# Step 0- Install and Load the Libraries
if (!require("ggplot2")) install.packages("ggplot2")
if (!require("reshape2")) install.packages("reshape2")
library(ggplot2)
library(reshape2)
# Step 1- CLV Analysis
data <- data.frame(
  customer_id = c(1, 2, 3, 4, 5),
  total_spent = c(500, 600, 700, 800, 900),
  purchase_count = c(5, 6, 7, 8, 9),
  customer_lifespan = c(3, 3.5, 4, 5, 6) # years
)
avg_purchase_value <- data$total_spent / data$purchase_count
purchase_frequency <- data$purchase_count / 1 # Assuming 1 year period for simplicity
clv <- avg_purchase_value * purchase_frequency * data$customer_lifespan
data$clv <- clv
print(data)
# Interpretation:  Every customer has an average purchase value of 100 (e.g. 500/5), so CLV = 100 × purchase count × lifespan.
# Step 2- Basic Cohort Analysis (Revenue by Acquisition Month)
cohort_data <- data.frame(
  customer_id = c(1, 2, 3, 4, 5),
  acquisition_date = as.Date(c("2020-01-01", "2020-02-01", "2020-01-01", "2020-03-01", "2020-02-01")),
  total_spent = c(500, 600, 700, 800, 900)
)
cohort_data$cohort_month <- format(cohort_data$acquisition_date, "%Y-%m")
cohort_summary <- aggregate(total_spent ~ cohort_month, data = cohort_data, FUN = sum)
print(cohort_summary)
# Interpretation:  The 2020-02 cohort generated the highest revenue (1,500), followed by 2020-01 (1,200) and 2020-03 (800).
# Step 3- Simulate Transaction Data for Cohort Analysis
set.seed(123)
cohort_data <- data.frame(
  customer_id = rep(1:10, each = 5),  # 10 customers, 5 transactions each
  acquisition_date = as.Date(c("2022-01-01", "2022-01-15", "2022-02-01", "2022-02-15", "2022-03-01")),
  transaction_date = sample(seq.Date(from = as.Date("2022-01-01"),
                                     to = as.Date("2022-12-31"), by = "days"), 50, replace = TRUE),
  total_spent = sample(50:200, 50, replace = TRUE)
)
head(cohort_data)
cohort_data$acquisition_month <- format(cohort_data$acquisition_date, "%Y-%m")
head(cohort_data)
# Step 4- Create the Cohort Summary (Customers and Revenue by Period)
cohort_data$period <- as.numeric(difftime(cohort_data$transaction_date,
                                          cohort_data$acquisition_date, units = "weeks")) %/% 4
num_customers_summary <- aggregate(customer_id ~ acquisition_month + period,
                                   data = cohort_data,
                                   FUN = function(x) length(unique(x)))
colnames(num_customers_summary) <- c("acquisition_month", "period", "num_customers")
total_revenue_summary <- aggregate(total_spent ~ acquisition_month + period,
                                   data = cohort_data,
                                   FUN = sum)
colnames(total_revenue_summary) <- c("acquisition_month", "period", "total_revenue")
cohort_summary <- merge(num_customers_summary, total_revenue_summary,
                        by = c("acquisition_month", "period"))
cohort_summary <- cohort_summary[order(cohort_summary$acquisition_month,
                                       cohort_summary$period), ]
print(cohort_summary)
# Interpretation:  The table shows, for each acquisition-month cohort, how many customers made purchases in each 4-week period after acquisition and how much revenue they generated.
# Step 5- Cohort Retention Matrix and Heatmap
library(ggplot2)
library(reshape2)
cohort_matrix <- reshape(
  data = cohort_summary[, c("acquisition_month", "period", "num_customers")],
  timevar = "period",          # The column to spread across as headers
  idvar = "acquisition_month", # The column to keep as row identifiers
  direction = "wide"           # Specify long to wide transformation
)
cohort_matrix[is.na(cohort_matrix)] <- 0
colnames(cohort_matrix) <- gsub("num_customers.", "", colnames(cohort_matrix))
cohort_matrix <- cohort_matrix[, c("acquisition_month",
  as.character(sort(as.numeric(colnames(cohort_matrix)[-1]))))]
print(cohort_matrix)
matrix_data <- as.matrix(cohort_matrix[, -1])
rownames(matrix_data) <- cohort_matrix$acquisition_month
image(
  1:ncol(matrix_data), 1:nrow(matrix_data), t(matrix_data),
  col = colorRampPalette(c("white", "blue"))(100),
  xlab = "Months Since Acquisition",
  ylab = "Cohort (Acquisition Month)",
  main = "Cohort Retention Heatmap",
  axes = FALSE
)
axis(1, at = 1:ncol(matrix_data), labels = colnames(matrix_data))
axis(2, at = 1:nrow(matrix_data), labels = rownames(matrix_data))
# Interpretation:  Darker blue cells mean more active customers.
# Step 6- Cohort Revenue Table and Matrix
cohort_revenue <- aggregate(
  total_spent ~ acquisition_month + period,
  data = cohort_data,
  FUN = sum
)
cohort_revenue <- cohort_revenue[order(cohort_revenue$acquisition_month,
                                       cohort_revenue$period), ]
colnames(cohort_revenue) <- c("acquisition_month", "period", "total_revenue")
print(cohort_revenue)
cohort_revenue_matrix <- reshape(
  data = cohort_revenue,
  timevar = "period",          # Column to spread across as column headers
  idvar = "acquisition_month", # Row identifiers
  direction = "wide"           # Convert from long to wide format
)
cohort_revenue_matrix[is.na(cohort_revenue_matrix)] <- 0
colnames(cohort_revenue_matrix) <- gsub("total_revenue.", "", colnames(cohort_revenue_matrix))
cohort_revenue_matrix <- cohort_revenue_matrix[, c("acquisition_month",
  as.character(sort(as.numeric(colnames(cohort_revenue_matrix)[-1]))))]
print(cohort_revenue_matrix)
# Step 7- Cohort Revenue Heatmap
library(ggplot2)
cohort_revenue_long <- reshape2::melt(as.data.frame(cohort_revenue_matrix),
                                      id.vars = "acquisition_month",
                                      variable.name = "period",
                                      value.name = "total_revenue")
ggplot(cohort_revenue_long, aes(x = period, y = acquisition_month)) +
  geom_tile(aes(fill = total_revenue), color = "white") +
  scale_fill_gradient(low = "white", high = "blue") +
  labs(
    title = "Cohort Revenue Heatmap",
    x = "Months Since Acquisition",
    y = "Cohort (Acquisition Month)"
  ) +
  theme_minimal()
# Interpretation:  Darker cells show higher revenue. The highest revenue comes from the 2022-02 cohort in period 10 (634) and the 2022-01 cohort in period 4 (544).
# Conclusion:
# CLV analysis showed that customer value increases with purchase frequency and lifespan (CLV from 1,500 to 5,400). Cohort analysis grouped customers by acquisition month and tracked their activity and revenue over time. The 2022-01 and 2022-02 cohorts showed good retention and revenue, while the 2022-03 cohort dropped off after the first few months. Marketers can use these insights to reward high-CLV customers, repeat the acquisition strategies of strong cohorts and run retention campaigns for weak cohorts.
