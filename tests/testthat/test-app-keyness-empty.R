test_that("an empty keyness result is explained, with the group sizes", {
  env <- app_env("keyness.R")
  d <- data.frame(doc_id = c("a", "a", "b", "c", "d"), docSelected = c(TRUE, TRUE, TRUE, TRUE, FALSE),
                  keyness_group = c(1, 1, 2, 2, 1))
  m <- env$keynessEmptyMessage(d, "two_corpus", "bonferroni")
  expect_match(m, "different between the two groups with the Bonferroni correction")
  expect_match(m, "Group 1: 1 documents, Group 2: 2 documents", fixed = TRUE)
  expect_false(grepl("correction", env$keynessEmptyMessage(d, "reference_corpus", "none") |> sub(pattern = "less strict correction", replacement = "")))
})
