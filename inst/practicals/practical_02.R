# RMAJournal - Practical 2: Gain Proficiency in Visualizing Marketing Data Using R
# Run line by line in RStudio.

# Aim :  Learn how to visualize marketing data in R using Base R graphics and the ggplot2 package, and to interpret the visualizations from a marketing point of view.
# a. Create histograms, scatter plots, line plots and bar charts using Base R and ggplot2.
# b. Select the correct type of visualization for each marketing question.
# c. Customize the visualizations with titles, axis labels, colours and themes.
# d. Interpret the visualizations and draw marketing conclusions from them.
# Step 0 :  Install and load the library
if (!require("ggplot2")) install.packages("ggplot2")
library(ggplot2)
options(width = 95, stringsAsFactors = FALSE)
if (!dir.exists("plots")) dir.create("plots")
cat("R version :", R.version.string, "\n")
cat("ggplot2   :", as.character(packageVersion("ggplot2")), "\n")
# Question 1: Histogram Using Base R
# A retail company has recorded the monthly sales revenue (in lakh rupees) for twelve months: 12, 15, 14, 18, 20, 17, 22, 25, 21, 24, 28, 30.
# Q1 - The data and its descriptive statistics
sales <- c(12, 15, 14, 18, 20, 17, 22, 25, 21, 24, 28, 30)
sales
summary(sales)
cat("Standard deviation :", round(sd(sales), 4), "\n")
cat("Range              :", range(sales), "\n")
cat("Number of months   :", length(sales), "\n")
# Q1.1 to Q1.5 - Histogram with title, labels and colour
hist(sales,
     main   = "Distribution of Monthly Sales Revenue",   # 2. title
     xlab   = "Sales Revenue",                           # 3. X axis label
     ylab   = "Frequency",                               # 4. Y axis label
     col    = "steelblue",                               # 5. colour
     border = "white")
# Q1.6 and Q1.7 - The frequency table behind the histogram
h <- hist(sales, plot = FALSE)
freq_table <- data.frame(
  Class_Interval = paste0("(", h$breaks[-length(h$breaks)], " , ",
                          h$breaks[-1], "]"),
  Frequency      = h$counts
)
freq_table
cat("Mean   =", round(mean(sales), 2), "  Median =", median(sales), "\n")
cat("The mean and the median are equal, so the distribution is symmetric\n")
cat("The modal class is the 20 to 25 interval\n")
# Answers and Interpretation
# 6. Description of the distribution
# Sales range from 12 to 30 lakh with a mean of 20.5 and a median of 20.5.
# 7. Unusual pattern
# The histogram is almost flat instead of bell shaped — no single revenue level dominates the year.
# 8. Marketing recommendation
# Because the spread reflects growth and not volatility, the drivers that lifted revenue from 12 to 30 lakh should be identified and continued.
# Question 2: Scatter Plot Using Base R
# A retailer records advertising expenditure (10, 12, 15, 18, 20, 23, 25, 27, 30, 32, 35, 38) and the corresponding sales (50, 55, 58, 65, 70, 74, 80, 82, 90, 95, 100, 108).
# Q2 - The data, the correlation and the regression line
advertising <- c(10, 12, 15, 18, 20, 23, 25, 27, 30, 32, 35, 38)
sales2      <- c(50, 55, 58, 65, 70, 74, 80, 82, 90, 95, 100, 108)
data.frame(Advertising = advertising, Sales = sales2)
cat("Correlation coefficient r =", round(cor(advertising, sales2), 4), "\n")
model2 <- lm(sales2 ~ advertising)
summary(model2)
# Q2.1 to Q2.5 - Scatter plot with colour and point style
plot(advertising, sales2,
     main = "Advertising Expenditure vs Sales",
     xlab = "Advertising Expenditure (Rs. Lakh)",
     ylab = "Sales (Rs. Lakh)",
     col  = "darkred",      # 5. colour of the points
     pch  = 19,             # 5. solid circle point style
     cex  = 1.4)
abline(model2, col = "steelblue", lwd = 2, lty = 2)
legend("topleft", legend = c("Observed month", "Fitted trend line"),
       col = c("darkred", "steelblue"), pch = c(19, NA),
       lty = c(NA, 2), bty = "n")
# Answers and Interpretation
# 6. Description of the relationship
# The points lie almost exactly on a straight rising line.
# 7. Positive or negative
# The relationship is clearly positive — as advertising expenditure increases, sales increase as well.
# 8. Why this does not prove causation
# A correlation only shows that two variables move together; it does not show which one moves the other.
# Question 3: Line Plot Using ggplot2
# The monthly retail sales for a year are 120, 135, 128, 150, 165, 172, 180, 176, 190, 205, 220 and 235 from January to December.
# Q3 - The monthly sales data
library(ggplot2)
monthly_sales <- data.frame(
  Month = c("Jan", "Feb", "Mar", "Apr", "May", "Jun",
            "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"),
  Sales = c(120, 135, 128, 150, 165, 172,
            180, 176, 190, 205, 220, 235)
)
monthly_sales$Month <- factor(monthly_sales$Month, levels = monthly_sales$Month)
str(monthly_sales)
monthly_sales
cat("Highest sales month :",
    as.character(monthly_sales$Month[which.max(monthly_sales$Sales)]),
    "with", max(monthly_sales$Sales), "\n")
cat("Lowest  sales month :",
    as.character(monthly_sales$Month[which.min(monthly_sales$Sales)]),
    "with", min(monthly_sales$Sales), "\n")
cat("Growth from Jan to Dec :", round((235 - 120) / 120 * 100, 2), "%\n")
# Q3.1 to Q3.6 - Line plot with points, labels and theme_minimal
p3 <- ggplot(monthly_sales, aes(x = Month, y = Sales, group = 1)) +
  geom_line(colour = "steelblue", linewidth = 1.2) +      # 2. geom_line
  geom_point(colour = "darkred", size = 3) +              # 3. geom_point
  labs(title = "Monthly Retail Sales Trend",              # 4. title
       x = "Month",                                       # 5. axis labels
       y = "Sales (Rs. Lakh)") +
  theme_minimal()                                         # 6. theme_minimal
print(p3)
# Answers and Interpretation
# 7. Month with the highest sales
# December, with sales of 235 lakh.
# 8. Overall trend
# The trend is strongly upward. Sales grew from 120 in January to 235 in December, an increase of 95.83 per cent in one year.
# 9. Marketing significance
# The business is growing steadily and the growth accelerates in the last quarter — October, November and December are the three best months, which points to a festive and year-end season.
# Question 4: Bar Chart Using ggplot2
# A retail company has recorded sales for five product categories: Electronics 450, Clothing 380, Groceries 520, Furniture 290 and Cosmetics 410.
# Q4 - Category sales, ranking and percentage share
product_sales <- data.frame(
  Category = c("Electronics", "Clothing", "Groceries", "Furniture", "Cosmetics"),
  Sales    = c(450, 380, 520, 290, 410)
)
product_sales
product_sales$Share_Percent <- round(product_sales$Sales / sum(product_sales$Sales) * 100, 2)
product_sales[order(-product_sales$Sales), ]
cat("Highest performing category :",
    product_sales$Category[which.max(product_sales$Sales)], "\n")
cat("Lowest  performing category :",
    product_sales$Category[which.min(product_sales$Sales)], "\n")
cat("Total sales of all the categories :", sum(product_sales$Sales), "\n")
# Q4.1 to Q4.4 - Bar chart using geom_col
p4 <- ggplot(product_sales, aes(x = reorder(Category, -Sales), y = Sales, fill = Category)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = Sales), vjust = -0.4, size = 3.8) +
  scale_fill_brewer(palette = "Set2") +
  labs(title = "Sales Performance by Product Category",
       x = "Product Category",
       y = "Sales (Rs. Thousand)") +
  theme_minimal() +
  theme(legend.position = "none")
print(p4)
# Answers and Interpretation
# 1 to 4. The bar chart
# The chart is created with ggplot() and geom_col().
# 5. Highest performing category
# Groceries, with sales of 520, which is 25.37 per cent of the total.
# 6. Lowest performing category
# Furniture, with sales of 290, which is 14.15 per cent of the total.
# 7. Comparison of the categories
# Total sales across the five categories are 2050.
# 8. Two marketing strategies
# First, Groceries is a high frequency, footfall driving category.
# Question 5: Comprehensive Marketing Visualization
# A retail company wants to understand the relationship between advertising expenditure, customers and sales over twelve months.
# Q5 - The marketing data and the correlation matrix
marketing <- data.frame(
  Month       = c("Jan", "Feb", "Mar", "Apr", "May", "Jun",
                  "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"),
  Advertising = c(20, 22, 21, 25, 27, 29, 30, 31, 33, 35, 38, 40),
  Sales       = c(120, 135, 128, 150, 165, 172, 180, 176, 190, 205, 220, 235),
  Customers   = c(500, 540, 520, 580, 620, 650, 680, 670, 710, 750, 800, 850)
)
marketing$Month <- factor(marketing$Month, levels = marketing$Month)
str(marketing)
marketing
summary(marketing[, c("Advertising", "Sales", "Customers")])
cat("\nCorrelation matrix\n")
round(cor(marketing[, c("Advertising", "Sales", "Customers")]), 4)
marketing$Sales_per_Adv  <- round(marketing$Sales / marketing$Advertising, 2)
marketing$Sales_per_Cust <- round(marketing$Sales / marketing$Customers, 4)
marketing[, c("Month", "Advertising", "Sales", "Customers",
              "Sales_per_Adv", "Sales_per_Cust")]
# Q5.1 and Q5.2 - Advertising vs Sales with a trend line
p5a <- ggplot(marketing, aes(x = Advertising, y = Sales)) +
  geom_point(colour = "darkred", size = 3.2) +
  geom_smooth(method = "lm", formula = y ~ x, se = TRUE,
              colour = "steelblue", fill = "lightblue") +
  labs(title = "Advertising Expenditure vs Sales",
       subtitle = "Linear trend line with a 95% confidence band",
       x = "Advertising Expenditure (Rs. Lakh)",
       y = "Sales (Rs. Lakh)") +
  theme_minimal()
print(p5a)
# Q5.3 - Customers vs Sales
p5b <- ggplot(marketing, aes(x = Customers, y = Sales)) +
  geom_point(colour = "darkgreen", size = 3.2) +
  geom_smooth(method = "lm", formula = y ~ x, se = TRUE,
              colour = "orange", fill = "moccasin") +
  labs(title = "Number of Customers vs Sales",
       x = "Number of Customers",
       y = "Sales (Rs. Lakh)") +
  theme_minimal()
print(p5b)
# Q5.4 - Line chart of the monthly sales trend
p5c <- ggplot(marketing, aes(x = Month, y = Sales, group = 1)) +
  geom_line(colour = "steelblue", linewidth = 1.2) +
  geom_point(colour = "darkred", size = 3) +
  geom_text(aes(label = Sales), vjust = -1, size = 3) +
  labs(title = "Monthly Sales Trend",
       x = "Month", y = "Sales (Rs. Lakh)") +
  theme_minimal()
print(p5c)
# Answers and Interpretation
# 1 to 5. The three visualizations
# The first chart plots Advertising against Sales with geom_point() and a linear trend line added by geom_smooth(method = “lm”) together with its 95 per cent confidence band.
# 6. Comparison of the three visualizations
# The three charts answer three different questions.
# 7. Two marketing insights
# First, customers explain sales slightly better than advertising does (0.9990 against 0.9964).
# 8. Two actionable recommendations
# First, move part of the incremental budget away from raw advertising and into retention and basket building — loyalty offers, bundles and cross-selling — because revenue per customer is rising while the return on each advertising rupee is falling.
# Question 6: Marketing Data Exploration
# A retail company has collected the age and annual spending of fourteen customers.
# Q6.1 - Examine the variables in the dataset
customer_data <- data.frame(
  Age      = c(18, 21, 25, 28, 32, 35, 38, 42, 45, 48, 52, 55, 60, 65),
  Spending = c(1200, 1500, 1800, 2200, 2500, 2800, 3100, 3500,
               3700, 4000, 4200, 4500, 4800, 5000)
)
str(customer_data)
customer_data
summary(customer_data)
cat("Age      -> numerical, continuous (the explanatory variable)\n")
cat("Spending -> numerical, continuous (the response variable)\n")
cat("Correlation between Age and Spending =",
    round(cor(customer_data$Age, customer_data$Spending), 4), "\n")
model6 <- lm(Spending ~ Age, data = customer_data)
summary(model6)
# Q6.2 - Distribution of customer spending (histogram)
p6a <- ggplot(customer_data, aes(x = Spending)) +
  geom_histogram(binwidth = 600, fill = "steelblue", colour = "white") +
  labs(title = "Distribution of Customer Spending",
       x = "Spending (Rs.)", y = "Number of Customers") +
  theme_minimal()
print(p6a)
# Q6.3 - Relationship between age and spending (scatter plot)
p6b <- ggplot(customer_data, aes(x = Age, y = Spending)) +
  geom_point(colour = "darkred", size = 3.2) +
  geom_smooth(method = "lm", formula = y ~ x, se = TRUE,
              colour = "steelblue", fill = "lightblue") +
  labs(title = "Customer Age vs Spending",
       subtitle = "An almost perfect positive linear relationship",
       x = "Age (Years)", y = "Spending (Rs.)") +
  theme_minimal()
print(p6b)
# Q6.3 - Spending compared across age groups (boxplot)
customer_data$Age_Group <- cut(customer_data$Age,
                               breaks = c(17, 30, 45, 65),
                               labels = c("18-30 Young", "31-45 Middle", "46-65 Senior"))
table(customer_data$Age_Group)
aggregate(Spending ~ Age_Group, data = customer_data, mean)
p6c <- ggplot(customer_data, aes(x = Age_Group, y = Spending, fill = Age_Group)) +
  geom_boxplot(alpha = 0.8) +
  scale_fill_brewer(palette = "Set2") +
  labs(title = "Customer Spending across Age Groups",
       x = "Age Group", y = "Spending (Rs.)") +
  theme_minimal() + theme(legend.position = "none")
print(p6c)
# Answers and Interpretation
# 1. Examine the variables
# The dataset has 14 observations and 2 variables, with no missing values.
# 2. Visualization for the distribution of spending
# A histogram is the correct choice, because the distribution of a single continuous variable is what has to be shown.
# 3. Visualization for the relationship between age and spending
# A scatter plot is the correct choice, because two continuous variables have to be compared.
# 4 and 5. Creating the plots
# All three are created with ggplot2, each with a title supplied through labs(), labelled axes and theme_minimal().
# 6. Main marketing insights
# The relationship between age and spending is almost perfectly positive: r = 0.9952 and R² = 0.9905.
# Question 7: Marketing Campaign Analysis
# A company conducted five marketing campaigns — Email, Social Media, Search, Television and Print — recording the expenditure, the customers reached and the sales generated by each.
# Q7.1 - Explore the campaign dataset
campaign <- data.frame(
  Campaign    = c("Email", "Social Media", "Search", "Television", "Print"),
  Expenditure = c(20, 35, 30, 60, 25),
  Customers   = c(450, 720, 680, 800, 300),
  Sales       = c(90, 145, 135, 160, 70)
)
str(campaign)
campaign
summary(campaign[, c("Expenditure", "Customers", "Sales")])
campaign$ROI            <- round((campaign$Sales - campaign$Expenditure) /
                                   campaign$Expenditure * 100, 2)
campaign$Cost_per_Cust  <- round(campaign$Expenditure * 100000 / campaign$Customers, 2)
campaign$Sales_per_Cust <- round(campaign$Sales * 100000 / campaign$Customers, 2)
campaign[order(-campaign$ROI), ]
# Q7.4 to Q7.6 - Identify the best campaigns
cat("Highest sales      :", campaign$Campaign[which.max(campaign$Sales)],
    "with", max(campaign$Sales), "lakh\n")
cat("Highest customers  :", campaign$Campaign[which.max(campaign$Customers)],
    "with", max(campaign$Customers), "customers\n")
cat("Highest ROI        :", campaign$Campaign[which.max(campaign$ROI)],
    "with", max(campaign$ROI), "%\n")
cat("Lowest  ROI        :", campaign$Campaign[which.min(campaign$ROI)],
    "with", min(campaign$ROI), "%\n")
cat("Cheapest per customer :", campaign$Campaign[which.min(campaign$Cost_per_Cust)],
    "at Rs.", min(campaign$Cost_per_Cust), "\n")
cat("\nCorrelation between Expenditure and Sales     =",
    round(cor(campaign$Expenditure, campaign$Sales), 4), "\n")
cat("Correlation between Expenditure and Customers =",
    round(cor(campaign$Expenditure, campaign$Customers), 4), "\n")
# Q7.2 and Q7.3 - Sales generated by each campaign
p7a <- ggplot(campaign, aes(x = reorder(Campaign, -Sales), y = Sales, fill = Campaign)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = Sales), vjust = -0.4, size = 3.8) +
  scale_fill_brewer(palette = "Set2") +
  labs(title = "Sales Generated by Each Marketing Campaign",
       x = "Campaign", y = "Sales (Rs. Lakh)") +
  theme_minimal() + theme(legend.position = "none")
print(p7a)
# Q7.6 - Expenditure compared with the sales it produced
p7b <- ggplot(campaign, aes(x = Expenditure, y = Sales)) +
  geom_point(aes(colour = Campaign, size = Customers)) +
  geom_text(aes(label = Campaign), vjust = -1.6, size = 3.3) +
  scale_size(range = c(4, 11)) +
  scale_colour_brewer(palette = "Dark2") +
  labs(title = "Campaign Expenditure vs Sales",
       subtitle = "The size of each bubble is the number of customers reached",
       x = "Expenditure (Rs. Lakh)", y = "Sales (Rs. Lakh)") +
  theme_minimal()
print(p7b)
# Q7.7 - Return on investment of each campaign
p7c <- ggplot(campaign, aes(x = reorder(Campaign, -ROI), y = ROI, fill = ROI)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = paste0(ROI, "%")), vjust = -0.4, size = 3.6) +
  scale_fill_gradient(low = "indianred", high = "seagreen") +
  labs(title = "Return on Investment of Each Campaign",
       x = "Campaign", y = "ROI (%)") +
  theme_minimal() + theme(legend.position = "none")
print(p7c)
# Answers and Interpretation
# 1. Exploring the dataset
# There are 5 observations and 4 variables.
# 2 and 3. Suitable visualizations
# Three charts are used. A bar chart compares the sales of each campaign, which is the simplest comparison of one measure across categories.
# 4. Campaign generating the highest sales
# Television, with sales of 160 lakh.
# 5. Campaign generating the highest number of customers
# Television, with 800 customers.
# 6. Expenditure compared with performance
# Expenditure is positively but not proportionally related to performance — the correlation with sales is 0.7871 and with customers 0.7570.
# 7. Three marketing insights
# First, the biggest campaign is the least efficient one: Television leads on both sales and customers but is last on return on investment, so its scale is being bought at a poor price.
# 8. Two recommendations for future campaigns
# First, move a part of the Television budget into Email and Search, which convert at more than twice the return.
# Question 8: Customer Segment Analysis
# A retailer has collected the number of customers, the average spending and the purchase frequency for four segments — Young Adults, Professionals, Families and Seniors.
# Q8.1 - Categorical and numerical variables
segments <- data.frame(
  Segment            = c("Young Adults", "Professionals", "Families", "Seniors"),
  Customers          = c(420, 580, 720, 300),
  Average_Spending   = c(1800, 3200, 4100, 2600),
  Purchase_Frequency = c(4, 7, 9, 5)
)
str(segments)
segments
cat("Segment            -> CATEGORICAL (nominal)\n")
cat("Customers          -> NUMERICAL (discrete count)\n")
cat("Average_Spending   -> NUMERICAL (continuous)\n")
cat("Purchase_Frequency -> NUMERICAL (discrete count)\n")
segments$Revenue_Potential <- segments$Customers * segments$Average_Spending *
                              segments$Purchase_Frequency
segments$Revenue_Share     <- round(segments$Revenue_Potential /
                                      sum(segments$Revenue_Potential) * 100, 2)
segments[order(-segments$Revenue_Potential), ]
# Q8.4 and Q8.5 - Identify the leading segments
cat("Highest average spending   :",
    segments$Segment[which.max(segments$Average_Spending)],
    "at Rs.", max(segments$Average_Spending), "\n")
cat("Highest purchase frequency :",
    segments$Segment[which.max(segments$Purchase_Frequency)],
    "at", max(segments$Purchase_Frequency), "purchases\n")
cat("Largest segment by size    :",
    segments$Segment[which.max(segments$Customers)],
    "with", max(segments$Customers), "customers\n")
cat("Highest revenue potential  :",
    segments$Segment[which.max(segments$Revenue_Potential)],
    "with Rs.", format(max(segments$Revenue_Potential), big.mark = ","), "\n")
# Q8.2 and Q8.3 - Average spending of each segment
p8a <- ggplot(segments, aes(x = reorder(Segment, -Average_Spending),
                            y = Average_Spending, fill = Segment)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = Average_Spending), vjust = -0.4, size = 3.8) +
  scale_fill_brewer(palette = "Set2") +
  labs(title = "Average Spending by Customer Segment",
       x = "Customer Segment", y = "Average Spending (Rs.)") +
  theme_minimal() + theme(legend.position = "none")
print(p8a)
# Q8.6 - All three segment measures in one bubble chart
p8b <- ggplot(segments, aes(x = Customers, y = Average_Spending)) +
  geom_point(aes(size = Purchase_Frequency, colour = Segment)) +
  geom_text(aes(label = Segment), vjust = -2.2, size = 3.4) +
  scale_size(range = c(6, 15), name = "Purchase\nFrequency") +
  scale_colour_brewer(palette = "Dark2") +
  labs(title = "Customer Segments: Size, Spending and Frequency",
       subtitle = "The bubble further to the top right is the most valuable segment",
       x = "Number of Customers", y = "Average Spending (Rs.)") +
  theme_minimal()
print(p8b)
# Answers and Interpretation
# 1. Categorical and numerical variables
# Segment is the only categorical variable and it is nominal, since the four segments have no natural order.
# 2 and 3. Appropriate visualizations
# A bar chart is used for average spending, because one numerical measure is being compared across a nominal category.
# 4. Highest average spending
# Families, with an average spending of 4,100 rupees.
# 5. Highest purchase frequency
# Families, with 9 purchases.
# 6. Which segment should receive greater marketing attention
# Families, without any doubt. This segment wins on all three measures at once: it is the largest with 720 customers, it spends the most at 4,100 rupees and it buys most often at 9 purchases.
# 7. Marketing recommendations
# Families should receive the primary investment — family sized packs and bundles, weekend and school-holiday promotions and a loyalty programme built around their high purchase frequency.
# Question 9: Digital Marketing Performance
# A company records the clicks, conversions and cost of five digital channels — Email, Instagram, Facebook, Google Ads and YouTube.
# Q9 - Explore the digital marketing dataset
digital_marketing <- data.frame(
  Channel     = c("Email", "Instagram", "Facebook", "Google Ads", "YouTube"),
  Clicks      = c(1200, 2500, 2100, 3200, 2800),
  Conversions = c(120, 180, 150, 300, 240),
  Cost        = c(10000, 18000, 16000, 25000, 22000)
)
str(digital_marketing)
digital_marketing
digital_marketing$Conversion_Rate  <- round(digital_marketing$Conversions /
                                              digital_marketing$Clicks * 100, 2)
digital_marketing$Cost_per_Click   <- round(digital_marketing$Cost /
                                              digital_marketing$Clicks, 2)
digital_marketing$Cost_per_Convers <- round(digital_marketing$Cost /
                                              digital_marketing$Conversions, 2)
digital_marketing[order(-digital_marketing$Conversion_Rate), ]
cat("\nCorrelation between Clicks and Conversions =",
    round(cor(digital_marketing$Clicks, digital_marketing$Conversions), 4), "\n")
cat("Correlation between Cost and Conversions   =",
    round(cor(digital_marketing$Cost, digital_marketing$Conversions), 4), "\n")
cat("\nBest conversion rate     :",
    digital_marketing$Channel[which.max(digital_marketing$Conversion_Rate)],
    "at", max(digital_marketing$Conversion_Rate), "%\n")
cat("Cheapest per conversion  :",
    digital_marketing$Channel[which.min(digital_marketing$Cost_per_Convers)],
    "at Rs.", min(digital_marketing$Cost_per_Convers), "\n")
cat("Most conversions         :",
    digital_marketing$Channel[which.max(digital_marketing$Conversions)],
    "with", max(digital_marketing$Conversions), "\n")
# Q9.1 - Relationship between clicks and conversions
p9a <- ggplot(digital_marketing, aes(x = Clicks, y = Conversions)) +
  geom_point(aes(colour = Channel, size = Cost)) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE,
              colour = "grey45", linetype = "dashed") +
  geom_text(aes(label = Channel), vjust = -2, size = 3.3) +
  scale_size(range = c(4, 11)) +
  scale_colour_brewer(palette = "Dark2") +
  labs(title = "Clicks vs Conversions by Digital Channel",
       subtitle = "The size of each bubble is the cost of the channel",
       x = "Clicks", y = "Conversions") +
  theme_minimal()
print(p9a)
# Q9.2 - Conversion rate of each channel
p9b <- ggplot(digital_marketing, aes(x = reorder(Channel, -Conversion_Rate),
                                     y = Conversion_Rate, fill = Channel)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = paste0(Conversion_Rate, "%")), vjust = -0.4, size = 3.6) +
  scale_fill_brewer(palette = "Set2") +
  labs(title = "Conversion Rate by Digital Marketing Channel",
       x = "Channel", y = "Conversion Rate (%)") +
  theme_minimal() + theme(legend.position = "none")
print(p9b)
# Q9.3 - Cost required to buy one conversion
p9c <- ggplot(digital_marketing, aes(x = reorder(Channel, Cost_per_Convers),
                                     y = Cost_per_Convers, fill = Cost_per_Convers)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = Cost_per_Convers), vjust = -0.4, size = 3.6) +
  scale_fill_gradient(low = "seagreen", high = "indianred") +
  labs(title = "Cost per Conversion by Channel",
       subtitle = "A shorter bar means a cheaper customer",
       x = "Channel", y = "Cost per Conversion (Rs.)") +
  theme_minimal() + theme(legend.position = "none")
print(p9c)
# Answers and Interpretation
# 1. Relationship between clicks and conversions
# The relationship is strong and positive with r = 0.9272, but it is not perfect.
# 2. Comparison of the channels
# Ranked by conversion rate: Email 10.00 per cent, Google Ads 9.38 per cent, YouTube 8.57 per cent, Instagram 7.20 per cent and Facebook 7.14 per cent.
# 3. Relationship between cost and conversions
# The correlation between cost and conversions is 0.9621, which is stronger than the correlation between clicks and conversions.
# 4 and 5. The visualizations
# A bubble chart of clicks against conversions, with the bubble size showing cost and a dashed regression line, examines the first relationship.
# 6. The most effective channel
# The answer depends on which measure is used, and both answers are worth stating.
# 7. Findings from a marketing perspective
# The cost per click is very similar across all five channels, from 7.20 to 8.33 rupees, so the channels are not competing on the price of traffic.
# Question 10: Sales Performance Analysis
# A retail company records its quarterly sales for the three years 2024, 2025 and 2026.
# Q10.1 - Explore the quarterly sales dataset
sales_data <- data.frame(
  Quarter = c("Q1", "Q2", "Q3", "Q4",
              "Q1", "Q2", "Q3", "Q4",
              "Q1", "Q2", "Q3", "Q4"),
  Year    = c(2024, 2024, 2024, 2024,
              2025, 2025, 2025, 2025,
              2026, 2026, 2026, 2026),
  Sales   = c(120, 135, 150, 180,
              140, 155, 170, 210,
              160, 175, 195, 240)
)
sales_data$Year    <- factor(sales_data$Year)
sales_data$Quarter <- factor(sales_data$Quarter, levels = c("Q1", "Q2", "Q3", "Q4"))
str(sales_data)
sales_data
summary(sales_data$Sales)
# Q10.5 and Q10.6 - Yearly totals and quarterly averages
yearly <- aggregate(Sales ~ Year, data = sales_data, sum)
yearly$Growth_Percent <- c(NA, round(diff(yearly$Sales) / head(yearly$Sales, -1) * 100, 2))
yearly
quarterly <- aggregate(Sales ~ Quarter, data = sales_data, mean)
quarterly$Share_Percent <- round(quarterly$Sales / sum(quarterly$Sales) * 100, 2)
quarterly
with(sales_data, tapply(Sales, list(Quarter, Year), sum))
cat("\nStrongest quarter :", as.character(quarterly$Quarter[which.max(quarterly$Sales)]),
    "with an average of", round(max(quarterly$Sales), 2), "lakh\n")
cat("Weakest   quarter :", as.character(quarterly$Quarter[which.min(quarterly$Sales)]),
    "with an average of", round(min(quarterly$Sales), 2), "lakh\n")
# Q10.2 and Q10.3 - Quarterly sales compared across the three years
p10a <- ggplot(sales_data, aes(x = Quarter, y = Sales, fill = Year)) +
  geom_col(position = "dodge", width = 0.7) +
  geom_text(aes(label = Sales), position = position_dodge(width = 0.7),
            vjust = -0.4, size = 3) +
  scale_fill_brewer(palette = "Set2") +
  labs(title = "Quarterly Sales Comparison Across Three Years",
       x = "Quarter", y = "Sales (Rs. Lakh)") +
  theme_minimal()
print(p10a)
# Q10.4 - The seasonal pattern repeated by every year
p10b <- ggplot(sales_data, aes(x = Quarter, y = Sales, colour = Year, group = Year)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +
  scale_colour_brewer(palette = "Dark2") +
  labs(title = "Seasonal Sales Pattern by Year",
       subtitle = "The same Q1 to Q4 climb repeats in every year",
       x = "Quarter", y = "Sales (Rs. Lakh)") +
  theme_minimal()
print(p10b)
# Answers and Interpretation
# 4. Trend and seasonal pattern
# Both are present and they are easy to separate.
# 5. Comparison across the three years
# Every individual quarter improved in every year — Q1 went 120, 140, 160; Q2 went 135, 155, 175; Q3 went 150, 170, 195; and Q4 went 180, 210, 240.
# 6. The strongest quarter
# Q4, with an average of 210 lakh across the three years and the single best result of 240 lakh in 2026.
# 7. Short management report
# The business has grown for three consecutive years, from 585 lakh in 2024 to 770 lakh in 2026, an overall increase of 31.6 per cent.
# Question 11: Integrated Marketing Analysis
# A retail company provides the price, advertising expenditure, sales and number of customers for five products A to E. Examine the variables and identify their types, determine which visualizations are appropriate, create them in R, compare the products, analyse the relationship between advertising and sales and between customers and sales, identify the best-performing product and any important patterns, write three marketing insights and give two actionable recommendations.
# Q11.1 - Examine the variables and identify their types
retail <- data.frame(
  Product     = c("A", "B", "C", "D", "E"),
  Price       = c(100, 150, 200, 120, 180),
  Advertising = c(10, 15, 20, 12, 18),
  Sales       = c(120, 180, 250, 140, 210),
  Customers   = c(80, 110, 160, 95, 140)
)
str(retail)
retail
summary(retail[, -1])
cat("Product     -> CATEGORICAL (nominal)\n")
cat("Price       -> NUMERICAL (continuous)\n")
cat("Advertising -> NUMERICAL (continuous)\n")
cat("Sales       -> NUMERICAL (discrete count of units)\n")
cat("Customers   -> NUMERICAL (discrete count)\n")
# Q11.5, Q11.6 and Q11.7 - Correlations and derived measures
round(cor(retail[, c("Price", "Advertising", "Sales", "Customers")]), 4)
retail$Revenue        <- retail$Price * retail$Sales
retail$Sales_per_Cust <- round(retail$Sales / retail$Customers, 2)
retail$Adv_Efficiency <- round(retail$Sales / retail$Advertising, 2)
retail
cat("\nBest product by units sold :", retail$Product[which.max(retail$Sales)],
    "with", max(retail$Sales), "units\n")
cat("Best product by revenue    :", retail$Product[which.max(retail$Revenue)],
    "with Rs.", format(max(retail$Revenue), big.mark = ","), "\n")
cat("Best product by customers  :", retail$Product[which.max(retail$Customers)],
    "with", max(retail$Customers), "customers\n")
# Q11.4 - Compare the performance of the products
p11a <- ggplot(retail, aes(x = Product, y = Sales, fill = Product)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = Sales), vjust = -0.4, size = 3.8) +
  scale_fill_brewer(palette = "Set2") +
  labs(title = "Units Sold by Product",
       x = "Product", y = "Sales (Units)") +
  theme_minimal() + theme(legend.position = "none")
print(p11a)
# Q11.5 - Relationship between advertising and sales
p11b <- ggplot(retail, aes(x = Advertising, y = Sales)) +
  geom_point(aes(colour = Product), size = 5) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE,
              colour = "grey45", linetype = "dashed") +
  geom_text(aes(label = Product), vjust = -1.5, size = 4) +
  scale_colour_brewer(palette = "Dark2") +
  labs(title = "Advertising vs Sales by Product",
       x = "Advertising (Rs. Lakh)", y = "Sales (Units)") +
  theme_minimal() + theme(legend.position = "none")
print(p11b)
# Q11.6 - Relationship between customers and sales
p11c <- ggplot(retail, aes(x = Customers, y = Sales)) +
  geom_point(aes(colour = Product), size = 5) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE,
              colour = "grey45", linetype = "dashed") +
  geom_text(aes(label = Product), vjust = -1.5, size = 4) +
  scale_colour_brewer(palette = "Dark2") +
  labs(title = "Customers vs Sales by Product",
       x = "Number of Customers", y = "Sales (Units)") +
  theme_minimal() + theme(legend.position = "none")
print(p11c)
# Answers and Interpretation
# 3 and 4. Comparing the products
# Product C leads on every single measure: 250 units sold, 160 customers and revenue of 50,000 rupees.
# 5. Relationship between advertising and sales
# Strong and positive, with r = 0.9944.
# 6. Relationship between customers and sales
# Also strong and positive, with r = 0.9910.
# 7. The best-performing product
# Product C. It sells the most units at 250, attracts the most customers at 160, earns the most revenue at 50,000 rupees, and is also the most advertising-efficient at 12.50 units of sales per lakh of advertising.
# 8. Important patterns in the data
# The most important pattern is one the bar chart cannot show.
# 9. Three marketing insights
# First, Product C is the flagship of the portfolio: it leads on units, customers and revenue simultaneously and converts advertising into sales more efficiently than any other product.
# 10. Two actionable recommendations
# First, increase the budget share going to C and E, which return the most units per rupee of advertising, and raise D's budget above the fixed 10 per cent rule as a test, since D is currently the least efficient at 11.67 and it is not known whether that is the product or the budget rule.
