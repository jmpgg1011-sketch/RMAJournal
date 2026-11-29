.practical_titles <- c(
  "Tabulate and Summarize Marketing Data",
  "Gain Proficiency in Visualizing Marketing Data Using R",
  "Design & Conduct Experiments for Marketing Campaigns",
  "Hypothesis Testing and Power Calculation",
  "Calculate and Predict Customer Lifetime Value (CLV)",
  "Apply CLV Analysis and Cohort Analysis in Marketing Analytics",
  "Social Media Data Extraction and Analysis",
  "Market Basket Analysis and Recommender System",
  "Customer Segmentation Using RFM Analysis",
  "A/B Testing for Marketing Campaigns"
)

.check_n <- function(n) {
  if (length(n) != 1L || is.na(n) || !is.numeric(n) ||
      n != as.integer(n) || n < 1 || n > length(.practical_titles)) {
    stop("'n' must be a whole number from 1 to ", length(.practical_titles),
         ". Use show_practicals() to see the list.", call. = FALSE)
  }
  as.integer(n)
}

.practical_file <- function(n, ext) {
  f <- system.file("practicals", sprintf("practical_%02d.%s", n, ext),
                   package = "RMAJournal")
  if (!nzchar(f)) stop("Practical file not found. Please reinstall RMAJournal.", call. = FALSE)
  f
}

#' List all practicals in the journal
#'
#' Prints the number and title of every Retail Marketing Analytics practical
#' included in the package.
#'
#' @return Invisibly, a data frame with columns `No` and `Title`.
#' @examples
#' show_practicals()
#' @export
show_practicals <- function() {
  out <- data.frame(No = seq_along(.practical_titles), Title = .practical_titles)
  cat("RMAJournal - Retail Marketing Analytics Practicals\n")
  cat(strrep("-", 60), "\n", sep = "")
  for (i in out$No) cat(sprintf("%2d. %s\n", i, out$Title[i]))
  cat(strrep("-", 60), "\n", sep = "")
  cat("Use show_practical(n) to read one, practical_code(n) for its R code.\n")
  invisible(out)
}

#' Show one practical
#'
#' Prints the aim, objectives, step-by-step R code and interpretations of a
#' practical, exactly as written in the journal.
#'
#' @param n Practical number, from 1 to 10.
#' @param code_only If `TRUE`, print only the runnable R code.
#' @return Invisibly, the printed text as a character vector.
#' @examples
#' show_practical(1)
#' show_practical(5, code_only = TRUE)
#' @export
show_practical <- function(n, code_only = FALSE) {
  n <- .check_n(n)
  txt <- if (isTRUE(code_only)) practical_code(n) else
    readLines(.practical_file(n, "txt"), encoding = "UTF-8", warn = FALSE)
  cat(txt, sep = "\n")
  invisible(txt)
}

#' Get the R code of a practical
#'
#' Returns the full R script of a practical. Explanation lines are kept as
#' comments, so the script can be run from top to bottom.
#'
#' @param n Practical number, from 1 to 10.
#' @return A character vector, one element per line of code.
#' @examples
#' code <- practical_code(10)
#' head(code, 20)
#' @export
practical_code <- function(n) {
  n <- .check_n(n)
  readLines(.practical_file(n, "R"), encoding = "UTF-8", warn = FALSE)
}

#' Save the R script of a practical to a file
#'
#' Copies the R script of a practical to a folder and, in an interactive
#' session, opens it in the editor (for example RStudio).
#'
#' @param n Practical number, from 1 to 10.
#' @param dir Folder to save the script in. Defaults to a temporary folder.
#' @param open If `TRUE`, open the saved script in the editor.
#' @return Invisibly, the path of the saved script.
#' @examples
#' path <- save_practical(4, open = FALSE)
#' file.exists(path)
#' @export
save_practical <- function(n, dir = tempdir(), open = interactive()) {
  n <- .check_n(n)
  if (!dir.exists(dir)) dir.create(dir, recursive = TRUE)
  dest <- file.path(dir, sprintf("practical_%02d.R", n))
  file.copy(.practical_file(n, "R"), dest, overwrite = TRUE)
  if (isTRUE(open)) utils::file.edit(dest)
  message("Saved: ", dest)
  invisible(dest)
}

#' Path to a dataset used in the practicals
#'
#' Practical 1 uses `superstore_data.csv` and Practical 3 uses
#' `Student_Activity_Three_Datasets.xlsx`. Both are installed with the package.
#'
#' @param file File name. Leave empty to list the available files.
#' @return The full path of the file, or the available file names.
#' @examples
#' rma_data()
#' head(read.csv(rma_data("superstore_data.csv"))[, 1:5])
#' @export
rma_data <- function(file = NULL) {
  dir <- system.file("extdata", package = "RMAJournal")
  if (is.null(file)) return(list.files(dir))
  path <- file.path(dir, file)
  if (!file.exists(path)) stop("No dataset called '", file, "'. Use rma_data() to list them.", call. = FALSE)
  path
}
