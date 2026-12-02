# Question 42. Identify missing ratings, calculate item-item similarity and build a simple item-based recommender. Recommend two products for Customer_1 based on existing ratings.
# Dataset: P8_user_product_ratings.csv
# setwd("path/to/datasets")

data <- read.csv("P8_user_product_ratings.csv")
sum(is.na(data$Rating))                               # missing ratings
mat <- tapply(data$Rating, list(data$Customer_ID, data$Product), mean)   # rating matrix
sim <- cor(mat, use = "pairwise.complete.obs")       # item-item similarity
sim[sim < 0] <- 0                                     # keep only positive similarity
round(sim[1:4, 1:4], 2)
user    <- mat["Customer_1", ]
rated   <- names(user)[!is.na(user)]
unrated <- names(user)[is.na(user)]
score <- sim[unrated, rated] %*% user[rated] / rowSums(sim[unrated, rated])
round(sort(score[, 1], decreasing = TRUE), 2)            # predicted ratings
names(sort(score[, 1], decreasing = TRUE))[1:2]           # 2 recommendations
