test_that("SVO Sankey keeps a word that is subject and object in both columns", {
  env <- app_env("documents.R")
  df <- data.frame(
    subject = c("it", "we"), verb = c("make", "like"),
    object = c("sense", "it"), freq = c(5L, 3L)
  )
  sk <- env$svoSankeyData(df)

  expect_equal(sk$label, c("it", "we", "make", "like", "sense", "it"))
  # "we like it": the object "it" is node 5 (0-based), not the subject node 0
  expect_equal(sk$target[4], 5)
  # Every link goes left to right: subject -> verb -> object
  expect_true(all(sk$source < sk$target))
})
