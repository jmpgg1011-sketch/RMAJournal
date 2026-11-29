# RMAJournal - Practical 9: Customer Segmentation Using RFM Analysis
# Run line by line in RStudio.

# Aim:  To segment retail customers using Recency, Frequency, and Monetary (RFM) analysis, apply clustering algorithms such as k-means and hierarchical clustering, interpret the characteristics of customer segments, and develop targeted marketing strategies.
# a. Prepare and summarize customer transaction data.
# b. Calculate recency, frequency, and monetary value.
# c. Create RFM scores and interpret customer purchasing behaviour.
# d. Apply k-means and hierarchical clustering.
# e. Describe the characteristics of different customer segments.
# f. Develop suitable marketing strategies for each segment.
# Dataset used:
# 1. Simulated retail transaction dataset – 25 transactions of 10 customers (created in R)
# Step 0- Install and Load the Packages
if (!require("dplyr")) install.packages("dplyr")
if (!require("ggplot2")) install.packages("ggplot2")
if (!require("cluster")) install.packages("cluster")
library(dplyr)
library(ggplot2)
library(cluster)
# Step 1- Create a Sample Retail Transaction Dataset
transactions <- data.frame(
  CustomerID = c(
    "C101", "C101", "C101",
    "C102", "C102",
    "C103", "C103", "C103", "C103",
    "C104",
    "C105", "C105",
    "C106", "C106", "C106",
    "C107",
    "C108", "C108", "C108",
    "C109", "C109",
    "C110", "C110", "C110", "C110"
  ),
  PurchaseDate = as.Date(c(
    "2025-11-10", "2025-11-20", "2025-11-28",
    "2025-10-15", "2025-11-05",
    "2025-11-01", "2025-11-15", "2025-11-22",
    "2025-11-29",
    "2025-08-10",
    "2025-11-18", "2025-11-25",
    "2025-09-20", "2025-10-15", "2025-11-10",
    "2025-07-12",
    "2025-11-12", "2025-11-20", "2025-11-27",
    "2025-10-01", "2025-11-15",
    "2025-11-05", "2025-11-12", "2025-11-20",
    "2025-11-29"
  )),
  Amount = c(
    1200, 1500, 1800,
    800, 900,
    500, 700, 650, 850,
    600,
    2500, 2200,
    1000, 1200, 1100,
    400,
    900, 1100, 1000,
    700, 800,
    1500, 1700, 1800, 2000
  )
)
print(transactions)
str(transactions)
nrow(transactions)
colSums(is.na(transactions))
# Interpretation:  The dataset has 25 transactions of 10 customers (C101–C110) with 3 columns – CustomerID (character), PurchaseDate (Date) and Amount (numeric).
# Step 2- Clean and Validate the Data
sum(duplicated(transactions))
transactions <- transactions %>%
  distinct()
transactions <- transactions %>%
  filter(
    !is.na(CustomerID),
    !is.na(PurchaseDate),
    !is.na(Amount)
  )
transactions <- transactions %>%
  filter(Amount > 0)
summary(transactions)
# Interpretation:  There are 0 duplicate rows and no missing or negative amounts, so all 25 transactions are kept.
# Step 3- Calculate RFM Measures
reference_date <- as.Date("2025-12-01")
rfm <- transactions %>%
  group_by(CustomerID) %>%
  summarise(
    Recency = as.numeric(
      reference_date - max(PurchaseDate)
    ),
    Frequency = n_distinct(PurchaseDate),
    Monetary = sum(Amount),
    .groups = "drop"
  )
print(rfm)
# Interpretation:  Using 1-Dec-2025 as the reference date: C110 and C103 purchased most recently (Recency = 2 days) and most often (Frequency = 4).
# Step 4- Calculate RFM Scores
make_score <- function(x, reverse = FALSE) {
  r <- rank(x, ties.method = "average")
  score <- ceiling(
    5 * r / length(x)
  )
  score <- pmax(1, pmin(5, score))
  if (reverse) {
    score <- 6 - score
  }
  as.integer(score)
}
rfm <- rfm %>%
  mutate(
    R_Score = make_score(Recency, reverse = TRUE),
    F_Score = make_score(Frequency),
    M_Score = make_score(Monetary),
    RFM_Score = paste0(
      R_Score, F_Score, M_Score
    )
  )
print(rfm)
# Interpretation:  C110 has the best RFM score 555 (recent, frequent and highest spender) – the best customer.
# Step 5- Apply K-Means Clustering
rfm_features <- rfm %>%
  select(Recency, Frequency, Monetary)
rfm_features <- rfm_features %>%
  mutate(
    Frequency = log1p(Frequency),
    Monetary = log1p(Monetary)
  )
rfm_scaled <- scale(rfm_features)
set.seed(123)
kmeans_model <- kmeans(
  rfm_scaled,
  centers = 3,
  nstart = 25
)
rfm$KMeans_Cluster <- factor(
  kmeans_model$cluster
)
print(rfm)
# Interpretation:  K-means divided the customers into 3 clusters: Cluster 2 = C101, C103, C106, C108, C110 (5 customers); Cluster 1 = C102, C105, C109 (3 customers); Cluster 3 = C104, C107 (2 customers).
# Step 6- Select the Number of Clusters
set.seed(123)
wss <- sapply(1:6, function(k) {
  kmeans(
    rfm_scaled,
    centers = k,
    nstart = 25
  )$tot.withinss
})
wss
plot(
  1:6,
  wss,
  type = "b",
  pch = 19,
  xlab = "Number of Clusters (K)",
  ylab = "Within-Cluster Sum of Squares",
  main = "Elbow Method for Choosing K"
)
# Interpretation:  The total within-cluster sum of squares falls from 27.0 (K = 1) to 5.75 (K = 2), 2.64 (K = 3), 1.65 (K = 4), 0.90 (K = 5) and 0.48 (K = 6).
# Silhouette Analysis:  The silhouette width measures how well each customer fits into the assigned cluster compared with other clusters.
sil <- silhouette(
  kmeans_model$cluster,
  dist(rfm_scaled)
)
plot(
  sil,
  main = "Silhouette Plot for K-Means Clustering"
)
mean(sil[, "sil_width"])
# Interpretation:  The average silhouette width is 0.485, which indicates a reasonable cluster structure – customers are, on average, closer to their own cluster than to other clusters.
# Step 7- Apply Hierarchical Clustering
distance_matrix <- dist(
  rfm_scaled,
  method = "euclidean"
)
hc_model <- hclust(
  distance_matrix,
  method = "ward.D2"
)
plot(
  hc_model,
  labels = rfm$CustomerID,
  main = "Hierarchical Clustering of Customers",
  xlab = "Customers",
  ylab = "Height",
  sub = ""
)
hc_clusters <- cutree(
  hc_model,
  k = 3
)
rfm$Hierarchical_Cluster <- factor(
  hc_clusters
)
print(as.data.frame(rfm))
table(KMeans = rfm$KMeans_Cluster, Hierarchical = rfm$Hierarchical_Cluster)
# Interpretation:  The dendrogram (Ward.D2 linkage) shows that C104 and C107 join each other first and are far from all other customers.
# Step 8- Describe Customer Segments
segment_summary <- rfm %>%
  group_by(KMeans_Cluster) %>%
  summarise(
    Number_of_Customers = n(),
    Average_Recency = mean(Recency),
    Average_Frequency = mean(Frequency),
    Average_Monetary = mean(Monetary),
    .groups = "drop"
  )
print(segment_summary)
# Interpretation:  Cluster 2 (5 customers): average recency 6.4 days, frequency 3.4, monetary 4,100 → High-value active customers.
# Step 9- Visualize Customer Segments
# A.  Recency versus Monetary Value
ggplot(
  rfm,
  aes(
    x = Recency,
    y = Monetary,
    color = KMeans_Cluster
  )
) +
  geom_point(size = 3) +
  labs(
    title = "Customer Segments: Recency and Monetary Value",
    x = "Recency (Days)",
    y = "Total Monetary Value",
    color = "Cluster"
  ) +
  theme_minimal()
# Interpretation:  Cluster 2 customers are at the top-left (low recency, high spending), Cluster 1 is in the middle and Cluster 3 customers (C104, C107) are at the bottom-right – they have not purchased for over 110 days and spent very little.
# B.  Frequency versus Monetary Value
ggplot(
  rfm,
  aes(
    x = Frequency,
    y = Monetary,
    color = KMeans_Cluster
  )
) +
  geom_point(size = 3) +
  labs(
    title = "Customer Segments: Frequency and Spending",
    x = "Purchase Frequency",
    y = "Total Monetary Value",
    color = "Cluster"
  ) +
  theme_minimal()
# Interpretation:  Spending increases with purchase frequency. Cluster 2 customers buy 3–4 times with high spending, Cluster 1 customers buy twice with moderate spending, and Cluster 3 customers bought only once with the lowest amount.
# C.  Compare Average RFM Values
segment_long <- segment_summary %>%
  select(
    KMeans_Cluster,
    Average_Recency,
    Average_Frequency,
    Average_Monetary
  ) %>%
  tidyr::pivot_longer(
    cols = starts_with("Average_"),
    names_to = "Measure",
    values_to = "Value"
  )
ggplot(
  segment_long,
  aes(
    x = KMeans_Cluster,
    y = Value,
    fill = KMeans_Cluster
  )
) +
  geom_col() +
  facet_wrap(
    ~ Measure,
    scales = "free_y"
  ) +
  labs(
    title = "RFM Profiles of Customer Segments",
    x = "Cluster",
    y = "Average Value"
  ) +
  theme_minimal() +
  theme(legend.position = "none")
# Interpretation:  Using separate scales for each measure, Cluster 2 has the highest average frequency (3.4) and monetary value (4,100) and the lowest recency (6.4), Cluster 3 has the highest recency (127.5) and lowest frequency (1) and monetary value (500), and Cluster 1 lies in between.
# Step 10- Develop Targeted Marketing Strategies
# • Cluster 2 – High-value active customers (C101, C103, C106, C108, C110): offer loyalty rewards, early access to new products and personalised services; C110 (RFM 555) should get VIP treatment.
# • Cluster 1 – Regular moderate spenders (C102, C105, C109): offer product bundles, cross-selling promotions and loyalty points to increase purchase frequency; give C105 (high spend) premium product suggestions.
# • Cluster 3 – Inactive / at-risk customers (C104, C107): send re-engagement messages and low-cost win-back offers (e.g. a discount on the next purchase) and test whether incentives improve response.
# Step 11- Compare the Two Clustering Methods
# • Method: K-means partitions customers into K clusters; hierarchical clustering builds a hierarchy of clusters.
# • Number of clusters: K-means needs K before fitting; hierarchical clustering lets us choose K by cutting the dendrogram.
# • Output: K-means gives cluster assignments and centroids; hierarchical gives a dendrogram and cluster assignments.
# • Scalability: K-means is efficient for large datasets; hierarchical clustering can be expensive for large datasets.
# • Main limitation: K-means is sensitive to initialization and scaling; hierarchical is sensitive to distance and linkage choice.
# • Result in this practical: both methods produced the same three customer groups (5, 3 and 2 customers).
# Conclusion:
# RFM analysis converted 25 transactions into recency, frequency and monetary values for 10 customers, and RFM scores identified C110 (555) as the best customer and C104/C107 (111) as the weakest. K-means and hierarchical clustering both found the same 3 segments – high-value active customers, regular moderate spenders and inactive customers – with an average silhouette width of 0.485. Targeted strategies such as loyalty rewards, bundles and win-back offers can now be applied to each segment.
