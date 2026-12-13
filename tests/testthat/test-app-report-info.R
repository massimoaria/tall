test_that("the report starts with an Info sheet on the corpus and model", {
  skip_if_not_installed("openxlsx")
  library(openxlsx)
  env <- app_env("tallReport.R")
  x <- data.frame(doc_id = c("a", "a", "b", "c"), docSelected = c(TRUE, TRUE, TRUE, FALSE))
  info <- env$reportInfo(x, "english", "ewt", "lemma", c("Overview", "KWIC"), "0.6.0",
                         time = as.POSIXct("2026-12-13 10:30"))
  expect_equal(info$Value[info$Item == "Documents"], "2")
  expect_equal(info$Value[info$Item == "Tokens"], "3")
  expect_equal(info$Value[info$Item == "Software"], "TALL 0.6.0")
  expect_equal(info$Value[info$Item == "Sheets"], "Overview, KWIC")
  # unknown values are left out
  expect_false("Model (treebank)" %in% env$reportInfo(x, "english", NULL)$Item)

  wb <- createWorkbook()
  addWorksheet(wb, "Overview")
  writeData(wb, "Overview", data.frame(a = 1))
  wb <- env$addInfoSheet(wb, info)
  f <- tempfile(fileext = ".xlsx")
  saveWorkbook(wb, f)
  expect_equal(getSheetNames(f), c("Info", "Overview"))
  back <- read.xlsx(f, sheet = "Info", startRow = 3)
  expect_equal(back$Value[back$Item == "Language"], "english")
})
