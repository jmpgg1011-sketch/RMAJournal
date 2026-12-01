# Q4. Product Recommendation System (20 Marks)
# Dataset: 04_purchase_history.csv
# setwd("C:/path/to/Datasets")

# ---- Task 1: Import, missing values and duplicates (3) ----
library(recommenderlab)
data <- read.csv("04_purchase_history.csv")
str(data)
colSums(is.na(data))
sum(duplicated(data))
data <- unique(na.omit(data))

# ---- Task 2: Customer-product rating matrix (4) ----
mat <- as(data, "realRatingMatrix")      # rows = customers, columns = products
mat
as(mat, "matrix")[1:5, 1:6]              # first 5 customers, 6 products

# ---- Task 3: Item-based collaborative filtering (5) ----
model <- Recommender(mat, method = "IBCF")
model

# ---- Task 4: Top 5 products for customer U001 (4) ----
rec <- predict(model, mat["U001", ], n = 5)
as(rec, "list")
