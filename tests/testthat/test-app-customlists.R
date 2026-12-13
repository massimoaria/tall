test_that("checkCustomLists drops the multiword table older .tall files hold", {
  env <- app_env("tallUtils.R")
  rake <- data.frame(`Multi-Words` = "hotel room", Freq = 12, Length = 2, RAKE = 3.1,
                     check.names = FALSE)
  expect_null(env$checkCustomLists(rake))

  lists <- data.frame(term = c("room", "staff"), upos = c("NOUN", "NOUN"))
  expect_identical(env$checkCustomLists(lists), lists)
  expect_null(env$checkCustomLists(NULL))
})
