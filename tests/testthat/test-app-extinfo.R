test_that("loadExtInfo validates the file before joining it", {
  skip_if_not_installed("openxlsx")
  env <- app_env("tallTextIO.R")
  txt <- data.frame(
    doc_id = c("doc_1", "doc_2", "doc_3"), text = c("a", "b", "c"),
    text_original = c("a", "b", "c"), doc_selected = TRUE
  )
  xlsx <- function(df) {
    f <- tempfile(fileext = ".xlsx")
    openxlsx::write.xlsx(df, f)
    f
  }

  expect_error(env$loadExtInfo(xlsx(data.frame(id = "doc_1", year = 2020)), txt), "no 'doc_id'")
  expect_error(env$loadExtInfo(xlsx(data.frame(doc_id = "x", year = 2020)), txt), "None of the doc_id")
  expect_error(
    env$loadExtInfo(xlsx(data.frame(doc_id = c("doc_1", "doc_1"), year = 1:2)), txt),
    "more than once"
  )

  info <- data.frame(doc_id = c("doc_1", "doc_2"), year = c(2020, 2021), text = "no")
  out <- env$loadExtInfo(xlsx(info), txt)
  expect_equal(attr(out, "extInfo")$matched, 2)
  expect_equal(out$year, c(2020, 2021, NA))
  expect_equal(out$text, txt$text) # the corpus text is never overwritten

  # Loading again replaces the column instead of creating year.x / year.y
  attr(out, "extInfo") <- NULL
  again <- env$loadExtInfo(xlsx(data.frame(doc_id = "doc_3", year = 1999)), out)
  expect_false(any(c("year.x", "year.y") %in% names(again)))
  expect_equal(again$year, c(NA, NA, 1999))
})
