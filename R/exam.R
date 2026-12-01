.exam_dir <- function(...) {
  p <- system.file("exam", ..., package = "RMAJournal")
  if (!nzchar(p)) stop("Exam files not found. Please reinstall RMAJournal.", call. = FALSE)
  p
}

.exam_titles <- c(
  "Social Media Engagement and Sentiment Analysis",
  "Customer Comment and Sentiment Analysis",
  "Market Basket Analysis Using Apriori",
  "Product Recommendation System",
  "RFM Analysis for Customer Segmentation",
  "RFM Analysis with K-Means Clustering",
  "A/B Testing of Email Marketing Campaigns",
  "A/B Testing of Website Designs"
)

#' Open the practical exam study PDF
#'
#' Opens the easy-version practical exam guide (8 solved questions with
#' short R code, output and answers) in the default PDF viewer.
#'
#' @param open If `TRUE`, open the PDF. If `FALSE`, only return its path.
#' @return Invisibly, the path of the PDF.
#' @examples
#' path <- exam_pdf(open = FALSE)
#' file.exists(path)
#' @export
exam_pdf <- function(open = interactive()) {
  path <- .exam_dir("RMA_Practical_Exam_EASY.pdf")
  if (isTRUE(open)) utils::browseURL(path)
  invisible(path)
}

#' Show or save the short R code of an exam question
#'
#' @param n Question number, from 1 to 8. Leave empty to list the questions.
#' @param save Folder to copy the script into (for example `"."`), or `NULL`
#'   to only print it.
#' @return Invisibly, the code (or the saved path).
#' @examples
#' exam_code()
#' exam_code(1)
#' @export
exam_code <- function(n = NULL, save = NULL) {
  if (is.null(n)) {
    for (i in seq_along(.exam_titles)) cat(sprintf("Q%d. %s\n", i, .exam_titles[i]))
    cat("Use exam_code(n) to see the code, exam_pdf() for the guide.\n")
    return(invisible(.exam_titles))
  }
  if (length(n) != 1L || is.na(n) || !is.numeric(n) || !(n %in% 1:8))
    stop("'n' must be a whole number from 1 to 8.", call. = FALSE)
  f <- list.files(.exam_dir("R_code"), pattern = sprintf("^Q%d_", n), full.names = TRUE)
  if (!is.null(save)) {
    dest <- file.path(save, basename(f))
    file.copy(f, dest, overwrite = TRUE)
    message("Saved: ", normalizePath(dest))
    return(invisible(dest))
  }
  code <- readLines(f, warn = FALSE)
  cat(code, sep = "\n")
  invisible(code)
}

#' Folder with the practical exam datasets
#'
#' Returns the folder that holds the eight exam CSV files, so you can run
#' `setwd(exam_data())` and then `read.csv("01_social_media.csv")`.
#'
#' @return The folder path.
#' @examples
#' list.files(exam_data())
#' @export
exam_data <- function() {
  .exam_dir("Datasets")
}
