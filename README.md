# RMAJournal

Ten **Retail Marketing Analytics** practicals in R, each with its aim, step-by-step code and interpretation.

## Install

```r
# one line, no extra packages needed
install.packages("https://github.com/jmpgg1011-sketch/RMAJournal/archive/main.tar.gz",,NULL)

# from CRAN (after it is accepted)
install.packages("RMAJournal")
```

## Use

```r
library(RMAJournal)

show_practicals()                    # list all 10 practicals
show_practical(5)                    # read Practical 5 (aim, code, interpretation)
show_practical(5, code_only = TRUE)  # only the R code
practical_code(8)                    # R code as a character vector
save_practical(3, dir = ".")         # save Practical 3 as an .R file and open it
rma_data()                           # datasets used by the practicals
help(package = "RMAJournal")
```

| No | Practical |
|---|---|
| 1 | Tabulate and Summarize Marketing Data |
| 2 | Gain Proficiency in Visualizing Marketing Data Using R |
| 3 | Design & Conduct Experiments for Marketing Campaigns |
| 4 | Hypothesis Testing and Power Calculation |
| 5 | Calculate and Predict Customer Lifetime Value (CLV) |
| 6 | Apply CLV Analysis and Cohort Analysis in Marketing Analytics |
| 7 | Social Media Data Extraction and Analysis |
| 8 | Market Basket Analysis and Recommender System |
| 9 | Customer Segmentation Using RFM Analysis |
| 10 | A/B Testing for Marketing Campaigns |

The practical scripts use packages such as ggplot2, dplyr, readxl, caret, arules and recommenderlab. Each script installs what it needs at the top.
