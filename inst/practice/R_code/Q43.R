# Question 43. Identify missing ratings and recommend one product to Customer_3 using a similarity-based approach. Explain the recommendation logic.
# Dataset: P8_user_product_ratings.csv
# setwd("path/to/datasets")

data <- read.csv("P8_user_product_ratings.csv")
sum(is.na(data$Rating))                               # missing ratings
mat <- tapply(data$Rating, list(data$Customer_ID, data$Product), mean)   # rating matrix
sim <- cor(mat, use = "pairwise.complete.obs")       # item-item similarity
sim[sim < 0] <- 0                                     # keep only positive similarity
round(sim[1:4, 1:4], 2)
user    <- mat["Customer_3", ]
rated   <- names(user)[!is.na(user)]
unrated <- names(user)[is.na(user)]
score <- sim[unrated, rated] %*% user[rated] / rowSums(sim[unrated, rated])
round(sort(score[, 1], decreasing = TRUE), 2)            # predicted ratings
names(which.max(score[, 1]))                              # 1 recommendation
