# Question 24. Build a multiple linear regression model to predict CLV using Average_Purchase_Value, Purchase_Frequency_Year and Customer_Lifespan_Years. Use an 80:20 train-test split and evaluate the model using RMSE.
# Dataset: P5_customer_clv.csv
# setwd("path/to/datasets")

data <- read.csv("P5_customer_clv.csv")
set.seed(123)
idx   <- sample(nrow(data), 0.8 * nrow(data))
train <- data[idx, ]
test  <- data[-idx, ]
model <- lm(CLV ~ Average_Purchase_Value + Purchase_Frequency_Year + Customer_Lifespan_Years, data = train)
summary(model)
pred <- predict(model, test)
sqrt(mean((test$CLV - pred)^2))                          # RMSE
