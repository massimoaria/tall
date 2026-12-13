test_that("confusion matrix labels are white on dark cells, black on light ones", {
  env <- app_env("doc_classification.R")
  col <- env$cmLabelColor(c(0, 5, 100), low = "#fff7ec", high = "#7F0000")
  expect_equal(col[1], "black")
  expect_equal(col[3], "white")

  # A constant table does not divide by zero
  expect_equal(env$cmLabelColor(c(3, 3), "#fff7ec", "#7F0000"), c("black", "black"))
})
