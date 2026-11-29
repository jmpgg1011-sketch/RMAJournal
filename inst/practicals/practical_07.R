# RMAJournal - Practical 7: Social Media Data Extraction and Analysis
# Run line by line in RStudio.

# Aim:  To extract and analyse social media data to understand customer behaviour and preferences in retail marketing using data cleaning, sentiment analysis, engagement metrics, and graphical visualization in R.
# a. Understand the importance of social media analytics in retail marketing.
# b. Clean and preprocess customer comments and engagement data.
# c. Classify customer comments into positive, negative, and neutral sentiments.
# d. Calculate and compare customer engagement metrics.
# e. Identify product preferences and customer concerns.
# f. Create charts to communicate marketing insights.
# Dataset used:
# 1. Simulated Retail Social Media dataset – 20 posts from Instagram, Facebook and X for Clothing, Footwear, Skincare and Electronics (created in R)
# Step 1- Install and Load R Packages
if (!require("ggplot2")) install.packages("ggplot2")
if (!require("dplyr")) install.packages("dplyr")
if (!require("stringr")) install.packages("stringr")
if (!require("tidyr")) install.packages("tidyr")
library(ggplot2)
library(dplyr)
library(stringr)
library(tidyr)
# Step 2- Create the Retail Social Media Dataset
retail_data <- data.frame(
  Post_ID = 1:20,
  Platform = c(
    "Instagram", "Facebook", "X", "Instagram",
    "Facebook", "X", "Instagram", "Facebook",
    "X", "Instagram", "Facebook", "X",
    "Instagram", "Facebook", "X", "Instagram",
    "Facebook", "X", "Instagram", "Facebook"
  ),
  Product = c(
    "Clothing", "Footwear", "Skincare", "Electronics",
    "Clothing", "Footwear", "Skincare", "Electronics",
    "Clothing", "Footwear", "Skincare", "Electronics",
    "Clothing", "Footwear", "Skincare", "Electronics",
    "Clothing", "Footwear", "Skincare", "Electronics"
  ),
  Comment = c(
    "Excellent quality and stylish design",
    "Very comfortable shoes",
    "Amazing product for glowing skin",
    "Poor battery life",
    "Beautiful collection and great quality",
    "Too expensive for the quality",
    "Love this product, excellent results",
    "Battery performance is disappointing",
    "Nice fabric and perfect fitting",
    "Comfortable and affordable shoes",
    "Product caused irritation",
    "Excellent features and performance",
    "Price is too high",
    "Great quality and good value",
    "Very effective and easy to use",
    "Poor quality and expensive",
    "Stylish design and comfortable fabric",
    "Not worth the money",
    "Amazing results and happy with purchase",
    "Good product but delivery was slow"
  ),
  Likes = c(
    120, 85, 150, 40, 100, 30, 180, 25, 90, 110,
    20, 130, 45, 95, 140, 35, 115, 28, 160, 70
  ),
  Shares = c(
    25, 15, 30, 5, 20, 4, 35, 3, 18, 22,
    2, 28, 6, 17, 26, 4, 24, 3, 32, 10
  ),
  Comments_Count = c(
    18, 12, 22, 8, 16, 10, 25, 7, 15, 20,
    9, 19, 11, 14, 23, 8, 17, 12, 24, 13
  ),
  stringsAsFactors = FALSE
)
print(retail_data)
str(retail_data)
dim(retail_data)
# Interpretation:  The dataset contains 20 rows (posts) and 7 columns: Post_ID, Platform, Product, Comment, Likes, Shares and Comments_Count.
# Step 3- Data Cleaning and Preprocessing
colSums(is.na(retail_data))
sum(duplicated(retail_data))
retail_data <- retail_data %>%
  distinct(Post_ID, .keep_all = TRUE)
retail_data <- retail_data %>%
  filter(
    !is.na(Comment),
    !is.na(Product),
    !is.na(Platform)
  )
retail_data <- retail_data %>%
  mutate(
    Product = str_to_title(str_trim(Product)),
    Platform = str_to_title(str_trim(Platform)),
    Comment_Clean = str_to_lower(Comment),
    Comment_Clean = str_squish(Comment_Clean)
  )
print(retail_data[, c(
  "Post_ID", "Platform", "Product",
  "Comment", "Comment_Clean"
)])
# Interpretation:  There are no missing values in any column and 0 duplicate rows, so no records were removed.
# Step 4- Sentiment Analysis
positive_words <- c(
  "excellent", "great", "amazing", "love",
  "comfortable", "beautiful", "good", "stylish",
  "affordable", "effective", "happy", "perfect"
)
negative_words <- c(
  "poor", "expensive", "disappointing",
  "irritation", "slow", "high", "not"
)
classify_sentiment <- function(text) {
  words <- unlist(str_split(text, "\\s+"))
  positive_count <- sum(words %in% positive_words)
  negative_count <- sum(words %in% negative_words)
  if (positive_count > negative_count) {
    return("Positive")
  } else if (negative_count > positive_count) {
    return("Negative")
  } else {
    return("Neutral")
  }
}
retail_data$Sentiment <- sapply(
  retail_data$Comment_Clean,
  classify_sentiment
)
print(retail_data[, c(
  "Product", "Comment_Clean", "Sentiment"
)])
sentiment_summary <- retail_data %>%
  count(Sentiment, name = "Number_of_Comments")
print(sentiment_summary)
# Interpretation:  Out of 20 comments, 12 are Positive (60%), 7 are Negative (35%) and 1 is Neutral (5%).
# Step 5- Calculate Customer Engagement
# Formula:  Eᵢ = Lᵢ + Sᵢ + Cᵢ  (Total Engagement = Likes + Shares + Comments)
retail_data <- retail_data %>%
  mutate(
    Total_Engagement =
      Likes + Shares + Comments_Count
  )
print(retail_data[, c(
  "Post_ID", "Platform", "Product",
  "Likes", "Shares", "Comments_Count",
  "Total_Engagement"
)])
platform_engagement <- retail_data %>%
  group_by(Platform) %>%
  summarise(
    Total_Likes = sum(Likes),
    Total_Shares = sum(Shares),
    Total_Comments = sum(Comments_Count),
    Average_Engagement = mean(Total_Engagement),
    .groups = "drop"
  ) %>%
  arrange(desc(Average_Engagement))
print(platform_engagement)
# Interpretation:  Instagram has the highest average engagement per post (≈133.3) with 690 likes, 129 shares and 114 comments, followed closely by X (≈129.7).
# Step 6- Analyse Customer Product Preferences
product_interest <- retail_data %>%
  count(Product, name = "Total_Feedback") %>%
  arrange(desc(Total_Feedback))
print(product_interest)
product_sentiment <- retail_data %>%
  count(Product, Sentiment) %>%
  pivot_wider(
    names_from = Sentiment,
    values_from = n,
    values_fill = 0
  )
print(product_sentiment)
product_engagement <- retail_data %>%
  group_by(Product) %>%
  summarise(
    Average_Likes = mean(Likes),
    Average_Shares = mean(Shares),
    Average_Comments = mean(Comments_Count),
    Average_Engagement = mean(Total_Engagement),
    .groups = "drop"
  ) %>%
  arrange(desc(Average_Engagement))
print(product_engagement)
# Interpretation:  Each product received 5 feedback records.
# Step 7- Data Visualization
# A.  Bar Chart of Customer Sentiment
sentiment_summary <- retail_data %>%
  count(Sentiment)
ggplot(
  sentiment_summary,
  aes(x = Sentiment, y = n, fill = Sentiment)
) +
  geom_col() +
  labs(
    title = "Customer Sentiment in Retail Social Media",
    x = "Sentiment",
    y = "Number of Comments"
  ) +
  theme_minimal() +
  theme(legend.position = "none")
# Interpretation:  The bar chart shows Positive comments (12) are the highest, followed by Negative (7) and Neutral (1).
# B.  Average Engagement by Platform
ggplot(
  platform_engagement,
  aes(
    x = reorder(Platform, Average_Engagement),
    y = Average_Engagement
  )
) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Average Engagement by Platform",
    x = "Social Media Platform",
    y = "Average Engagement per Post"
  ) +
  theme_minimal()
# Interpretation:  Instagram has the longest bar (highest average engagement per post), followed by X and then Facebook.
# C.  Sentiment Across Product Categories
ggplot(
  retail_data,
  aes(x = Product, fill = Sentiment)
) +
  geom_bar(position = "stack") +
  labs(
    title = "Customer Sentiment Across Products",
    x = "Product Category",
    y = "Number of Comments",
    fill = "Sentiment"
  ) +
  theme_minimal()
# Interpretation:  Clothing and Skincare are mostly positive (4 of 5 each), Footwear is mixed (3 positive, 2 negative), and Electronics is mostly negative (3 of 5).
# D.  Scatter Plot of Likes and Shares
ggplot(
  retail_data,
  aes(
    x = Likes,
    y = Shares,
    color = Product
  )
) +
  geom_point(size = 3) +
  labs(
    title = "Relationship Between Likes and Shares",
    x = "Number of Likes",
    y = "Number of Shares",
    color = "Product"
  ) +
  theme_minimal()
# Interpretation:  The scatter plot shows a strong positive relationship between likes and shares – posts with more likes also get more shares.
# Step 8- Interpretation and Marketing Recommendations
# • Promote Skincare and Clothing: they have the most positive sentiment and high engagement – use them in featured campaigns and influencer posts.
# • Improve Electronics: address battery performance and quality complaints and improve delivery speed.
# • Review pricing of Footwear and Clothing: comments like 'too expensive' and 'price is too high' suggest discounts or value bundles.
# • Focus on Instagram: it gives the highest engagement per post; X can be used as the second platform.
# • Monitor negative feedback: respond quickly to complaints on social media to protect brand image.
# Conclusion:
# Social media data for 20 retail posts was cleaned, classified for sentiment and analysed for engagement. 60% of comments were positive, Instagram gave the highest average engagement (≈133 per post), Skincare was the most engaging and best-liked category, and Electronics received the most negative feedback
