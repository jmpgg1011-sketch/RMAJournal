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

## Practical exam guide (8 solved questions, easy code)

```r
exam_pdf()                  # open the PDF: code, output and answer for every task
exam_code()                 # list the 8 exam questions
exam_code(3)                # short R code of Q3 (Apriori)
exam_code(3, save = ".")    # save it as an .R file
setwd(exam_data())          # go to the exam datasets, then run the code
```

Direct PDF link: [RMA_Practical_Exam_EASY.pdf](inst/exam/RMA_Practical_Exam_EASY.pdf)

## 49 practice questions (solved, easy code)

```r
practice_pdf()                  # PDF: code, output and answer for all 49 questions
practice_doc()                  # same in Word (.docx)
practice_code()                 # list all 49 questions
practice_code(16)               # R code of Q16 (t-test)
practice_code(16, save = ".")   # save it as an .R file
setwd(practice_data())          # go to the practice datasets, then run the code
```

Direct links: [PDF](inst/practice/RMA_49_Practice_Questions_Solved.pdf) · [Word](inst/practice/RMA_49_Practice_Questions_Solved.docx) · [R code](inst/practice/R_code)

## Get every file at once

```r
get_all("RMA_files")   # copies practicals, exam guide, practice PDF/Word, R code and datasets to one folder
```

The practical scripts use packages such as ggplot2, dplyr, readxl, caret, arules and recommenderlab. Each script installs what it needs at the top.
