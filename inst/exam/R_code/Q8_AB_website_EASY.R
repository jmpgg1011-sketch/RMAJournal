# Q8. A/B Testing of Website Designs (20 Marks)
# Dataset: 08_website_ab_test.csv
# setwd("C:/path/to/Datasets")

# ---- Task 1: Import and count customers per version (3) ----
data <- read.csv("08_website_ab_test.csv")
str(data)
table(data$Version)

# ---- Task 2: CTR, conversion and mean revenue with plots (5) ----
ctr  <- tapply(data$Clicked,   data$Version, mean) * 100
conv <- tapply(data$Purchased, data$Version, mean) * 100
rev  <- tapply(data$Revenue,   data$Version, mean)
ctr; conv; rev
par(mfrow = c(1, 3))
barplot(ctr,  col = c("grey", "orange"), main = "CTR %")
barplot(conv, col = c("grey", "orange"), main = "Conversion %")
barplot(rev,  col = c("grey", "orange"), main = "Mean Revenue")
par(mfrow = c(1, 1))

# ---- Task 3: Test purchase conversion rates (4) ----
buyers <- tapply(data$Purchased, data$Version, sum)
prop.test(buyers, table(data$Version), correct = FALSE)

# ---- Task 4: Test mean revenue (4) ----
t.test(Revenue ~ Version, data = data)
