# Q2. Customer Comment and Sentiment Analysis (20 Marks)
# Dataset: 02_customer_comments.csv
# setwd("C:/path/to/Datasets")

# ---- Task 1: Import and clean (3) ----
data <- read.csv("02_customer_comments.csv")
str(data)
colSums(is.na(data))
data <- na.omit(data)
data <- unique(data)        # remove duplicate rows

# ---- Task 2: Text preprocessing (5) ----
data$clean <- tolower(data$Comment_Text)                 # lowercase
data$clean <- gsub("[[:punct:]]", "", data$clean)        # remove punctuation
data$clean <- gsub("\\b(the|is|a|an|and|with|my|for|was|of|in|to|will|very)\\b", "", data$clean)  # stop words
data$clean <- trimws(gsub(" +", " ", data$clean))        # remove extra spaces
head(data[, c("Comment_Text", "clean")])

# ---- Task 3: Classify sentiment (4) ----
negative <- "not|unhelpful|late|disappointed|poor|damaged"
positive <- "happy|excellent|loved|great|fast|beautiful|exceeded"
data$Sentiment <- ifelse(grepl(negative, data$clean), "Negative",
                  ifelse(grepl(positive, data$clean), "Positive", "Neutral"))
table(data$Sentiment)

# ---- Task 4: Visualise sentiment and engagement (4) ----
table(data$Platform, data$Sentiment)
data$Engagement <- data$Likes + data$Shares
tapply(data$Engagement, data$Platform, mean)
barplot(table(data$Sentiment), col = c("red", "grey", "green"), main = "Sentiment of Comments")
barplot(tapply(data$Engagement, data$Platform, mean), col = "skyblue",
        main = "Average Engagement by Platform")

# ---- Task 5: Summarise feedback (4) ----
sort(table(data$Comment_Text), decreasing = TRUE)
