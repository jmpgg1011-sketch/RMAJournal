# RMAJournal - Practical 5: Calculate and Predict Customer Lifetime Value (CLV)
# Run line by line in RStudio.

# Aim:  Calculate and predict Customer Lifetime Value (CLV) using different approaches and frameworks in R, and evaluate the accuracy and reliability of CLV prediction models.
# a. Calculate CLV using the simple formula (Average Purchase Value × Purchase Frequency × Customer Lifespan).
# b. Calculate Discounted CLV using the present value approach.
# c. Calculate Cohort-based CLV per customer.
# d. Predict CLV using a machine learning approach (linear regression with caret).
# e. Predict CLV using linear regression and logistic regression and evaluate accuracy (MAE, RMSE, R², Confusion Matrix, Accuracy, Precision, Recall, F1-Score, AUC).
# Dataset used:
# 1. Simulated customer purchase / cohort data (created in R)
# 2. mtcars dataset (built-in R dataset used as a CLV proxy)
# Customer Lifetime Value (CLV) is the total amount of money a business expects to earn from a customer during the entire time they remain a customer.
# Step 0- Install and Load the Libraries
if (!require("caret")) install.packages("caret")
if (!require("pROC")) install.packages("pROC", dependencies = TRUE)
library(caret)
library(pROC)
# Step 1- Simple CLV Calculation
# Formula:  CLV = Average Purchase Value × Purchase Frequency × Customer Lifespan
avg_purchase_value <- 50   # Average revenue per purchase
purchase_frequency <- 10   # Purchases per year
customer_lifespan <- 5     # Years the customer remains active
CLV_simple <- avg_purchase_value * purchase_frequency * customer_lifespan
CLV_simple
# Question: Imagine you own a coffee shop, and one of your regular customers, Sarah, spends $5 on coffee every week.
sarah_avg_purchase <- 5     # $5 per visit
sarah_frequency <- 52       # once every week = 52 purchases per year
sarah_lifespan <- 5         # stays a customer for 5 years
CLV_sarah <- sarah_avg_purchase * sarah_frequency * sarah_lifespan
CLV_sarah
# Q. Compute the CLV of Sarah.
# Ans.  Sarah spends $5 per week, i.e. 52 purchases per year, for 5 years.
# Step 2- Discounted CLV (Present Value Approach)
# Formula:  Discounted CLV = Σ (Revenue_t − Cost_t) / (1 + r)^t,  where r is the discount rate and t is the time period.
revenue <- c(100, 110, 120, 130, 140)   # Revenue for 5 years
cost <- c(20, 25, 30, 35, 40)           # Cost for 5 years
discount_rate <- 0.1                    # Discount rate
CLV_discounted <- sum((revenue - cost) / (1 + discount_rate)^(1:length(revenue)))
CLV_discounted
# Interpretation:  The yearly profits (Revenue − Cost) are 80, 85, 90, 95 and 100, i.e. 450 in total.
# Step 3- Cohort-Based CLV
cohorts <- data.frame(
  cohort = c("2020-Q1", "2020-Q2", "2020-Q3"),
  revenue = c(5000, 4000, 3000),
  cost = c(2000, 1500, 1000),
  customers = c(100, 80, 60)
)
cohorts$CLV <- (cohorts$revenue - cohorts$cost) / cohorts$customers
cohorts
# Interpretation:  CLV per customer is 30.00 for 2020-Q1, 31.25 for 2020-Q2 and 33.33 for 2020-Q3.
# Step 4- Machine Learning Approach
# Use predictive models (e.g., regression, random forest) with historical customer data to forecast CLV.
set.seed(123)
library(caret)
data <- data.frame(
  avg_purchase = runif(100, 50, 150),
  frequency = runif(100, 1, 10),
  lifespan = runif(100, 1, 5),
  CLV = runif(100, 100, 1000)
)
trainIndex <- createDataPartition(data$CLV, p=0.8, list=FALSE)
train <- data[trainIndex, ]
test <- data[-trainIndex, ]
model <- train(CLV ~ avg_purchase + frequency + lifespan, data=train, method="lm")
summary(model)
# Interpretation:  The caret linear model gives an intercept of 564.18, and none of the predictors (avg_purchase, frequency, lifespan) is significant (p-values 0.70, 0.93, 0.85).
# Step 5- Linear Regression: Predicting CLV as a Continuous Variable
data("mtcars")
set.seed(123)
train_indices <- sample(seq_len(nrow(mtcars)), size = 0.8 * nrow(mtcars))
train <- mtcars[train_indices, ]
test <- mtcars[-train_indices, ]
linear_model <- lm(mpg ~ hp + wt + cyl, data = train)
summary(linear_model)
# Interpretation:  Intercept (40.46): predicted mpg (CLV proxy) when hp, wt and cyl are zero. hp (−0.0138): each extra unit of horsepower lowers mpg by 0.0138, but it is not significant (p = 0.297). wt (−3.04): each unit increase in weight lowers mpg by 3.04 and is significant (p = 0.0017, **). cyl (−1.39): each additional cylinder lowers mpg by 1.39 and is significant (p = 0.038, *).
predictions <- predict(linear_model, newdata = test)
actual <- test$mpg
MAE <- mean(abs(predictions - actual))      # Mean Absolute Error
RMSE <- sqrt(mean((predictions - actual)^2)) # Root Mean Squared Error
R2 <- 1 - sum((actual - predictions)^2) / sum((actual - mean(actual))^2) # R-squared
cat("Model Evaluation Metrics:\n")
cat("MAE:", MAE, "\n")
cat("RMSE:", RMSE, "\n")
cat("R-squared:", R2, "\n")
# Interpretation:  MAE = 2.23: on average the predictions differ from the actual values by 2.23 units.
# Step 6- Logistic Regression: Predicting CLV Category (High vs Low)
data("mtcars")
mtcars$clv_category <- ifelse(mtcars$mpg > 20, 1, 0)
set.seed(123) # For reproducibility
train_indices <- sample(seq_len(nrow(mtcars)), size = 0.8 * nrow(mtcars))
train <- mtcars[train_indices, ]
test <- mtcars[-train_indices, ]
logistic_model <- glm(clv_category ~ hp + wt + cyl, data = train, family = binomial)
summary(logistic_model)
# Interpretation:  R gives the warnings 'algorithm did not converge' and 'fitted probabilities numerically 0 or 1 occurred'.
predicted_probabilities <- predict(logistic_model, newdata = test, type = "response")
predicted_classes <- ifelse(predicted_probabilities > 0.5, 1, 0)
actual <- test$clv_category
confusion_matrix <- table(Predicted = predicted_classes, Actual = actual)
print("Confusion Matrix:")
print(confusion_matrix)
accuracy <- sum(diag(confusion_matrix)) / sum(confusion_matrix)
precision <- confusion_matrix[2, 2] / sum(confusion_matrix[2, ])
recall <- confusion_matrix[2, 2] / sum(confusion_matrix[, 2])
f1_score <- 2 * (precision * recall) / (precision + recall)
cat("\nModel Evaluation Metrics:\n")
cat("Accuracy:", round(accuracy, 3), "\n")
cat("Precision:", round(precision, 3), "\n")
cat("Recall:", round(recall, 3), "\n")
cat("F1-Score:", round(f1_score, 3), "\n")
# Interpretation:  Confusion Matrix: True Negatives = 4 (low-value correctly classified), True Positives = 2 (high-value correctly classified), False Positives = 1 (one low-value predicted as high-value), False Negatives = 0.
library(pROC)
roc_curve <- roc(actual, predicted_probabilities)
auc_value <- auc(roc_curve)
cat("\nAUC (Area Under Curve):", round(auc_value, 3), "\n")
plot(roc_curve, main = "ROC Curve", col = "blue", lwd = 2)
# Interpretation:  AUC = 1, so on this test set the model ranks every high-value customer above every low-value customer; the ROC curve goes straight up to sensitivity 1.
# Conclusion:
# CLV was calculated using the simple formula (Sarah's CLV = $1,300), the discounted approach (337.57), and the cohort approach (highest CLV per customer for 2020-Q3 = 33.33). For prediction, linear regression explained 86% of the variance in training data with MAE 2.23 and RMSE 2.63 on the test data, and logistic regression classified High/Low CLV with 85.7% accuracy, 100% recall and AUC = 1. Strengths: good accuracy and recall. Weaknesses: one false positive, perfect separation in logistic regression and a very small test set. The models are reasonably reliable but more data and cross-validation would improve the CLV predictions.
