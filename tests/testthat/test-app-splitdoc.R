test_that("splitDoc accepts the 3-character separators the UI allows", {
  env <- app_env("tallTextIO.R")
  df <- data.frame(
    doc_id = "doc_1", text = "intro ### part one ### part two",
    doc_selected = TRUE, stringsAsFactors = FALSE
  )

  out <- env$splitDoc(df, word = "###")
  expect_equal(nrow(out), 3)
  expect_equal(out$text, c("intro ", "### part one ", "### part two"))

  # Shorter separators are still refused, as in the UI
  expect_identical(env$splitDoc(df, word = "##"), df)
})
