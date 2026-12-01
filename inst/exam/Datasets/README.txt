RETAIL MARKETING ANALYTICS PRACTICAL EXAM DATASETS
===================================================

All datasets in this folder are synthetic teaching datasets created for examination practice.
They do not contain real customer data.

Files:
01_social_media.csv
  Columns: Post_ID, Platform, Text, Likes, Shares, Comments, Sentiment
  For Question 1: engagement and sentiment analysis.

02_customer_comments.csv
  Columns: Comment_ID, Platform, Comment_Text, Likes, Shares
  For Question 2: text preprocessing and sentiment classification.
  Note: comments are short illustrative examples; students may use a lexicon-based method.

03_transactions.csv
  Columns: Transaction_ID, Product
  For Question 3: market basket analysis / Apriori.

04_purchase_history.csv
  Columns: Customer_ID, Product_ID, Rating
  For Question 4: recommendation systems / collaborative filtering.

05_retail_transactions.csv
  Columns: Customer_ID, Purchase_Date, Transaction_ID, Amount
  For Question 5: RFM analysis.
  Suggested reference date: 2026-01-01.

06_customer_transactions.csv
  Columns: Customer_ID, Date, Purchase_Amount
  For Question 6: RFM analysis and K-means clustering.
  Suggested reference date: 2025-11-01.

07_ab_test.csv
  Columns: Customer_ID, Group, Clicked, Converted, Revenue
  For Question 7: A/B test comparing existing and discount email campaigns.
  Group A and Group B each have 1,000 assigned customers.

08_website_ab_test.csv
  Columns: Customer_ID, Version, Clicked, Purchased, Revenue
  For Question 8: website A/B test.
  Versions A and B each have 1,200 assigned customers.

General notes:
- Binary event columns use 1 = event occurred and 0 = event did not occur.
- Revenue is zero for customers who did not purchase.
- These are synthetic data. Results may vary with the selected statistical method.
- For R, import a file with read.csv("filename.csv").
