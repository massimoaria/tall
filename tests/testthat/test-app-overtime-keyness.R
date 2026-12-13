keyness_env <- function() {
  env <- app_env("keyness.R")
  sys.source(testthat::test_path("..", "..", "inst", "tall", "tallOverTime.R"), envir = env)
  env
}

keyness_corpus <- function() {
  set.seed(31)
  common <- c("hotel", "room", "staff", "price", "breakfast", "location")
  drift <- list(c("smoking", "telephone", "fax"), c("internet", "cable", "booking"),
                c("wifi", "smartphone", "covid"))
  do.call(rbind, lapply(1:15, function(i) {
    p <- (i - 1) %/% 5 + 1
    n <- 200
    data.frame(
      doc_id = sprintf("d%02d", i), year = c(1995, 2005, 2020)[p],
      paragraph_id = 1L, sentence_id = 1L, sentence = "s",
      token_id = as.character(seq_len(n)),
      lemma = sample(c(common, drift[[p]]), n, TRUE,
                     prob = c(rep(1, 6), rep(1.5, 3))),
      upos = "NOUN", docSelected = TRUE, POSSelected = TRUE,
      stringsAsFactors = FALSE
    )
  })) |> transform(token = lemma)
}

test_that("Keyness over Time compares each period with the previous one", {
  env <- keyness_env()
  x <- keyness_corpus()
  ax <- env$overTimePeriods(x, "year")
  prev <- env$overTimeKeyness(x, ax, "previous", min.char = 2)
  rest <- env$overTimeKeyness(x, ax, "rest", min.char = 2)

  expect_equal(nrow(prev$shape), nrow(rest$shape) - 1)
  expect_equal(prev$first_period, "1995")
  expect_equal(as.character(prev$shape$`Compared with`), c("1995", "2005"))
  expect_true(all(rest$shape$`Compared with` == "rest of corpus"))
  expect_true("internet" %in% prev$keyness$token[prev$keyness$Period == "2005" &
                                                  prev$keyness$type == "type"])
  expect_true("wifi" %in% prev$focus)

  # keywords + anti-keywords = the period's rows
  per <- table(factor(prev$keyness$Period, levels = levels(prev$shape$Period)))
  expect_equal(as.integer(per[as.character(prev$shape$Period)]),
               prev$shape$Keywords + prev$shape$`Anti-keywords`)

  # trajectory covers every period, the first one included, and is per 1000
  expect_setequal(as.character(unique(prev$trajectory$Period)), c("1995", "2005", "2020"))
  w <- prev$trajectory[prev$trajectory$token == "wifi" & prev$trajectory$Period == "2020", ]
  expect_equal(w$`Frequency per 1000`,
               1000 * sum(x$lemma == "wifi" & x$year == 2020) / sum(x$year == 2020))
  expect_equal(prev$trajectory$Occurrences[prev$trajectory$token == "wifi" &
                                             prev$trajectory$Period == "1995"], 0)

  expect_equal(prev$thin, character(0))
  expect_error(env$overTimeKeyness(x, ax, "sideways"))
})

test_that("Keyness over Time: Bonferroni keeps a subset of the classic rows with the same G2", {
  env <- keyness_env()
  x <- keyness_corpus()
  ax <- env$overTimePeriods(x, "year")
  b <- env$overTimeKeyness(x, ax, "rest", min.char = 2, correction = "bonferroni")
  cl <- env$overTimeKeyness(x, ax, "rest", min.char = 2, correction = "classic")
  key <- function(k) paste(k$Period, k$token)
  expect_true(all(key(b$keyness) %in% key(cl$keyness)))
  m <- match(key(b$keyness), key(cl$keyness))
  expect_equal(b$keyness$G2, cl$keyness$G2[m])
})

test_that("Keyness over Time flags thin periods and draws its plots", {
  env <- keyness_env()
  x <- keyness_corpus()
  x$year[x$doc_id == "d15"] <- 2030
  ax <- env$overTimePeriods(x, "year")
  res <- env$overTimeKeyness(x, ax, "previous", min.char = 2)
  expect_true("2030" %in% res$thin)
  skip_if_not_installed("plotly")
  expect_s3_class(env$overTimeTrajectoryPlot(res, 5), "plotly")
  expect_s3_class(env$overTimeKeynessHeatmap(res), "plotly")
})
