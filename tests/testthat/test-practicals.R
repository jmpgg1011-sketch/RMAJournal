test_that("all 10 practicals are listed and readable", {
  out <- show_practicals()
  expect_equal(nrow(out), 10)
  for (i in 1:10) {
    expect_gt(length(practical_code(i)), 10)
    expect_output(show_practical(i), sprintf("PRACTICAL %d", i))
  }
})

test_that("every practical script is valid R code", {
  for (i in 1:10) {
    expect_silent(parse(text = practical_code(i)))
  }
})

test_that("bad practical numbers give a clear error", {
  expect_error(show_practical(0), "from 1 to 10")
  expect_error(show_practical(11), "from 1 to 10")
  expect_error(practical_code("a"), "from 1 to 10")
})

test_that("datasets are installed and scripts can be saved", {
  expect_true(all(c("superstore_data.csv", "Student_Activity_Three_Datasets.xlsx") %in% rma_data()))
  expect_true(file.exists(rma_data("superstore_data.csv")))
  path <- save_practical(1, dir = tempdir(), open = FALSE)
  expect_true(file.exists(path))
})
