# RMAJournal - Practical 8: Market Basket Analysis and Recommender System
# Run line by line in RStudio.

# Aim:  To analyse customer purchasing patterns using transactional data, identify frequently purchased product combinations through association rule mining, calculate support, confidence, and lift, and build and evaluate a recommendation system using collaborative filtering in R.
# a. Prepare and analyse retail transaction data.
# b. Identify frequent itemsets using the Apriori algorithm.
# c. Generate association rules and interpret support, confidence, and lift.
# d. Build a recommendation system using user-based collaborative filtering.
# e. Evaluate the quality of product recommendations.
# f. Develop marketing strategies based on customer preferences.
# Dataset used:
# 1. Simulated supermarket transaction data – 20 baskets (created in R)
# 2. Simulated customer–product rating matrix – 30 customers × 10 products (created in R)
# Step 0- Install and Load the Packages
if (!require("arules")) install.packages("arules")
if (!require("arulesViz")) install.packages("arulesViz")
if (!require("recommenderlab")) install.packages("recommenderlab")
if (!require("ggplot2")) install.packages("ggplot2")
library(arules)
library(arulesViz)
library(recommenderlab)
library(ggplot2)
# Part A: Market Basket Analysis
# Step 1- Create Retail Transaction Data
basket_list <- list(
  T1  = c("Bread", "Milk", "Butter"),
  T2  = c("Bread", "Milk"),
  T3  = c("Bread", "Butter", "Eggs"),
  T4  = c("Milk", "Butter", "Eggs"),
  T5  = c("Bread", "Milk", "Butter", "Eggs"),
  T6  = c("Bread", "Milk", "Biscuits"),
  T7  = c("Milk", "Coffee", "Biscuits"),
  T8  = c("Bread", "Milk", "Butter"),
  T9  = c("Coffee", "Biscuits", "Milk"),
  T10 = c("Bread", "Butter", "Eggs"),
  T11 = c("Milk", "Bread", "Butter"),
  T12 = c("Bread", "Milk", "Eggs"),
  T13 = c("Coffee", "Biscuits"),
  T14 = c("Bread", "Milk", "Butter", "Eggs"),
  T15 = c("Milk", "Butter", "Biscuits"),
  T16 = c("Bread", "Milk"),
  T17 = c("Bread", "Butter"),
  T18 = c("Milk", "Coffee", "Biscuits"),
  T19 = c("Bread", "Milk", "Butter"),
  T20 = c("Bread", "Eggs", "Milk")
)
print(basket_list)
length(basket_list)
# Step 2- Convert the Data into Transaction Format
transactions <- as(basket_list, "transactions")
inspect(transactions)
summary(transactions)
length(transactions)
itemLabels(transactions)
# Interpretation:  There are 20 transactions and 6 distinct items (Biscuits, Bread, Butter, Coffee, Eggs, Milk).
# Step 3- Identify Frequently Purchased Products
item_frequency <- itemFrequency(
  transactions,
  type = "absolute"
)
item_frequency <- sort(
  item_frequency,
  decreasing = TRUE
)
print(item_frequency)
itemFrequencyPlot(
  transactions,
  topN = 7,
  type = "absolute",
  main = "Frequency of Products Purchased"
)
# Interpretation:  Milk is the most frequently purchased product (16 of 20 transactions), followed by Bread (14), Butter (11), Eggs (7), Biscuits (6) and Coffee (4).
# Step 4- Understand Association Rule Mining
# A rule is written as A ⇒ B, where A is the antecedent (left-hand side) and B is the consequent (right-hand side).
# • Support: Support(A ⇒ B) = Count(A ∪ B) / N – proportion of all transactions containing both A and B.
# • Confidence: Confidence(A ⇒ B) = Support(A ∪ B) / Support(A) = P(B | A).
# • Lift: Lift(A ⇒ B) = Confidence(A ⇒ B) / Support(B).
N <- length(transactions)
count_bread  <- sum(sapply(basket_list, function(x) "Bread" %in% x))
count_butter <- sum(sapply(basket_list, function(x) "Butter" %in% x))
count_both   <- sum(sapply(basket_list, function(x) all(c("Bread", "Butter") %in% x)))
support    <- count_both / N
confidence <- count_both / count_bread
lift       <- confidence / (count_butter / N)
cat("Support:", support, "\nConfidence:", round(confidence, 4), "\nLift:", round(lift, 4), "\n")
# Interpretation:  For Bread ⇒ Butter: Bread and Butter appear together in 9 of 20 transactions, so Support = 9/20 = 0.45 (45%).
# Step 5- Apply the Apriori Algorithm
rules <- apriori(
  transactions,
  parameter = list(
    supp = 0.10,
    conf = 0.50,
    minlen = 2,
    maxlen = 3
  )
)
inspect(rules)
length(rules)
# Interpretation:  With minimum support 0.10, confidence 0.50 and rule length 2–3, the Apriori algorithm generated 25 rules.
# Step 6- Sort Rules by Confidence and Lift
rules_confidence <- sort(
  rules,
  by = "confidence",
  decreasing = TRUE
)
inspect(head(rules_confidence, 10))
rules_lift <- sort(
  rules,
  by = "lift",
  decreasing = TRUE
)
inspect(head(rules_lift, 10))
# Interpretation:  By confidence, the strongest rules are {Coffee} ⇒ {Biscuits} and {Coffee, Milk} ⇒ {Biscuits} with 100% confidence – every customer who bought coffee also bought biscuits.
# Step 7- Filter Useful Association Rules
bread_rules <- subset(
  rules,
  lhs %in% "Bread"
)
bread_rules <- sort(
  bread_rules,
  by = "lift",
  decreasing = TRUE
)
inspect(bread_rules)
# Interpretation:  Six rules have Bread on the left-hand side.
# Step 8- Visualize Association Rules
plot(
  rules,
  measure = c("support", "confidence"),
  shading = "lift",
  main = "Association Rules: Support and Confidence"
)
# Interpretation:  Each point is a rule plotted by support (x-axis) and confidence (y-axis), and darker red means higher lift.
# Part B: Build a Recommender System
# Step 9- Introduction to Collaborative Filtering
# Collaborative filtering recommends products using similarities in customer behaviour.
# Step 10- Create a Customer–Product Rating Dataset
set.seed(123)
n_customers <- 30
n_products <- 10
product_names <- c(
  "Bread", "Milk", "Butter", "Eggs",
  "Biscuits", "Coffee", "Tea", "Juice",
  "Chips", "Chocolate"
)
customer_names <- paste0(
  "Customer_", 1:n_customers
)
rating_matrix <- matrix(
  sample(
    1:5,
    n_customers * n_products,
    replace = TRUE
  ),
  nrow = n_customers,
  ncol = n_products
)
rownames(rating_matrix) <- customer_names
colnames(rating_matrix) <- product_names
missing_positions <- sample(
  seq_along(rating_matrix),
  size = round(0.45 * length(rating_matrix))
)
rating_matrix[missing_positions] <- NA
print(rating_matrix)
sum(is.na(rating_matrix))
# Step 11- Convert Ratings into a Recommenderlab Object
ratings <- as(
  rating_matrix,
  "realRatingMatrix"
)
ratings
as(ratings, "matrix")[1:5, ]
# Interpretation:  The realRatingMatrix contains 30 customers × 10 products with 165 observed ratings; 135 of the 300 cells (45%) are missing, meaning the customer has not rated that product.
# Step 12- Train a User-Based Collaborative Filtering Model
ubcf_model <- Recommender(
  ratings,
  method = "UBCF",
  parameter = list(
    method = "Cosine",
    nn = 10
  )
)
print(ubcf_model)
# Step 13- Generate Product Recommendations
target_customer <- "Customer_1"
customer_rating <- ratings[
  target_customer,
]
recommendations <- predict(
  ubcf_model,
  customer_rating,
  type = "topNList",
  n = 3
)
recommended_items <- as(
  recommendations,
  "list"
)
print(recommended_items)
# Interpretation:  Customer_1 has already rated 8 of the 10 products, so only Milk and Juice are unrated.
# Part C: Evaluate the Recommender System
# Step 14- Create a Training and Test Scheme
set.seed(456)
rowCounts(ratings)
ratings_eval <- ratings[rowCounts(ratings) > 2, ]
ratings_eval
scheme <- evaluationScheme(
  ratings_eval,
  method = "split",
  train = 0.80,
  given = 2,
  goodRating = 4
)
scheme
# Step 15- Evaluate Top-N Recommendations
evaluation_results <- evaluate(
  scheme,
  method = "UBCF",
  type = "topNList",
  n = c(1, 3, 5),
  parameter = list(
    method = "Cosine",
    nn = 10
  )
)
print(evaluation_results)
avg(evaluation_results)
plot(evaluation_results, annotate = TRUE, main = "ROC Curve of UBCF Recommender")
plot(evaluation_results, "prec/rec", annotate = TRUE, main = "Precision-Recall of UBCF Recommender")
# Interpretation:  Customer_24 has only 1 rating, so customers with 2 or fewer ratings were removed before the split (29 customers remain).
rating_results <- evaluate(
  scheme,
  method = "UBCF",
  type = "ratings",
  parameter = list(method = "Cosine", nn = 10)
)
avg(rating_results)
# Interpretation:  For rating prediction the UBCF model gives RMSE = 1.96, MSE = 3.85 and MAE = 1.62 on the 1–5 rating scale, meaning predictions are on average about 1.6 rating points away from the actual rating.
# Step 16- Develop Retail Marketing Recommendations
# • Coffee ⇒ Biscuits (confidence 100%, lift 3.33): create a coffee-and-biscuits combo offer and place them next to each other.
# • Bread ⇒ Butter (support 45%, lift 1.17): run a bread-and-butter promotion to encourage cross-selling.
# • Milk and Bread have the highest support: maintain adequate inventory to avoid stockouts.
# • Eggs ⇒ Bread / Butter (lift 1.22–1.30): test a breakfast bundle (eggs, bread, butter).
# • Personalised recommendations: recommend Juice and Milk to Customer_1 based on similar customers.
# • Low precision (0.16–0.20): collect more ratings / purchase data and try IBCF or other methods to reduce irrelevant suggestions.
# Conclusion:
# Market basket analysis on 20 transactions found Milk (16) and Bread (14) to be the most purchased items and generated 25 association rules. The strongest association is Coffee ⇒ Biscuits (confidence 100%, lift 3.33), and Bread ⇒ Butter is the most useful common rule (support 45%, lift 1.17). A user-based collaborative filtering model recommended Juice and Milk to Customer_1, and evaluation gave precision of 0.16–0.20 and recall of 0.17–0.67, with MAE 1.62 for rating prediction. These results support bundle offers, product placement and personalised recommendations, but should be tested on real data.
