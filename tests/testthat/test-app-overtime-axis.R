test_that("timeValues reads years and dates stored as text", {
  env <- app_env("tallOverTime.R")
  expect_equal(env$timeValues(c("2019", " 2020", NA, "")), c(2019, 2020, NA, NA))
  d <- env$timeValues(c("05/01/2020", "17/03/2021", "05/01/2020"))
  expect_s3_class(d, "Date")
  expect_equal(format(d), c("2020-01-05", "2021-03-17", "2020-01-05"))
  # month-first only when day-first cannot read the values
  expect_equal(format(env$timeValues(c("12/31/2020", "01/15/2021"))),
               c("2020-12-31", "2021-01-15"))
  expect_s3_class(env$timeValues(c("2020-01-05 10:30:00", "2021-02-01 08:00:00")),
                  "POSIXct")
  # "05-01-2020" must not be read as year 5 with %Y-%m-%d
  expect_equal(format(env$timeValues("05-01-2020")), "2020-01-05")
  expect_null(env$timeValues(c("hotel", "room")))
  expect_null(env$timeValues(c("2020-01-05", "later", "soon")))
  expect_equal(env$timeValues(c(3, 1)), c(3, 1))
})
