.practice_dir <- function(...) {
  p <- system.file("practice", ..., package = "RMAJournal")
  if (!nzchar(p)) stop("Practice files not found. Please reinstall RMAJournal.", call. = FALSE)
  p
}

#' Open the 49 practice questions (solved) as PDF
#'
#' Opens the PDF with all 49 practice questions: easy R code, output and a
#' short answer for each one.
#'
#' @param open If `TRUE`, open the file. If `FALSE`, only return its path.
#' @return Invisibly, the path of the PDF.
#' @examples
#' file.exists(practice_pdf(open = FALSE))
#' @export
practice_pdf <- function(open = interactive()) {
  path <- .practice_dir("RMA_49_Practice_Questions_Solved.pdf")
  if (isTRUE(open)) utils::browseURL(path)
  invisible(path)
}

#' Open the 49 practice questions (solved) as a Word file
#'
#' @param open If `TRUE`, open the file. If `FALSE`, only return its path.
#' @return Invisibly, the path of the .docx file.
#' @examples
#' file.exists(practice_doc(open = FALSE))
#' @export
practice_doc <- function(open = interactive()) {
  path <- .practice_dir("RMA_49_Practice_Questions_Solved.docx")
  if (isTRUE(open)) utils::browseURL(path)
  invisible(path)
}

#' Show or save the R code of a practice question
#'
#' @param n Question number, from 1 to 49. Leave empty to list all questions.
#' @param save Folder to copy the script into (for example `"."`), or `NULL`
#'   to only print it.
#' @return Invisibly, the code (or the saved path).
#' @examples
#' practice_code(1)
#' @export
practice_code <- function(n = NULL, save = NULL) {
  files <- sort(list.files(.practice_dir("R_code"), pattern = "[.]R$", full.names = TRUE))
  if (is.null(n)) {
    first <- vapply(files, function(f) readLines(f, n = 1L, warn = FALSE), "")
    cat(sub("^# ", "", first), sep = "\n")
    cat("\nUse practice_code(n) to see the code, practice_pdf() for the solved guide.\n")
    return(invisible(unname(first)))
  }
  if (length(n) != 1L || !is.numeric(n) || is.na(n) || !(n %in% 1:49))
    stop("'n' must be a whole number from 1 to 49.", call. = FALSE)
  f <- .practice_dir("R_code", sprintf("Q%02d.R", n))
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

#' Folder with the practice datasets
#'
#' Returns the folder with the CSV files used by the 49 practice questions,
#' so you can run `setwd(practice_data())` and then the code.
#'
#' @return The folder path.
#' @examples
#' list.files(practice_data())
#' @export
practice_data <- function() {
  .practice_dir("datasets")
}

#' Copy every file of the package to one folder
#'
#' Copies the 10 practicals, the practical exam guide and the 49 practice
#' questions (PDF, Word, R scripts and datasets) into a folder you choose,
#' so you can open them outside R.
#'
#' @param dir Folder to copy into. It is created if needed.
#' @param open If `TRUE`, open the folder after copying.
#' @return Invisibly, the folder path.
#' @examples
#' out <- get_all(file.path(tempdir(), "RMA_files"), open = FALSE)
#' list.files(out)
#' @export
get_all <- function(dir = "RMA_files", open = interactive()) {
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  for (s in c("practicals", "exam", "practice", "extdata")) {
    src <- system.file(s, package = "RMAJournal")
    if (nzchar(src)) file.copy(src, dir, recursive = TRUE, overwrite = TRUE)
  }
  out <- normalizePath(dir)
  message("All files copied to: ", out)
  if (isTRUE(open)) utils::browseURL(out)
  invisible(out)
}
