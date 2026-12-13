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

test_that("balancedCuts makes n contiguous non-empty groups with the smallest largest group", {
  env <- app_env("tallOverTime.R")
  brute_best <- function(w, n) {
    m <- length(w)
    cuts <- utils::combn(m - 1, n - 1)
    min(apply(cuts, 2, function(cc) {
      max(tapply(w, findInterval(seq_len(m), cc + 1) + 1, sum))
    }))
  }
  set.seed(1)
  shapes <- list(
    c(rep(1, 12), 5, 9, 20, 40),       # recent-heavy
    c(30, rep(1, 15)),                 # one heavy first value
    sample(1:10, 14, TRUE),
    rep(3, 9)
  )
  for (w in shapes) {
    for (n in 2:6) {
      g <- env$balancedCuts(w, n)
      expect_equal(length(unique(g)), n)
      expect_true(all(diff(g) %in% c(0, 1)))
      expect_equal(max(tapply(w, g, sum)), brute_best(w, n))
    }
  }
  expect_equal(env$balancedCuts(c(2, 3), 5), 1:2)
})

make_docs <- function(time, selected = TRUE) {
  data.frame(
    doc_id = rep(paste0("d", seq_along(time)), each = 2),
    year = rep(time, each = 2),
    docSelected = rep(selected, each = 2),
    stringsAsFactors = FALSE
  )
}

test_that("overTimePeriods keeps one period per value up to 30 values", {
  env <- app_env("tallOverTime.R")
  x <- make_docs(c(2001, 2001, 2003, NA, 2002), c(TRUE, TRUE, TRUE, TRUE, FALSE))
  ax <- env$overTimePeriods(x, "year")
  expect_equal(as.character(ax$periods$Period), c("2001", "2003"))
  expect_equal(ax$periods$Documents, c(2L, 1L))
  expect_equal(ax$n_undated, 1)
  expect_equal(ax$source, "numeric")
  expect_false(ax$bucketed)
  expect_setequal(ax$docs$doc_id, c("d1", "d2", "d3"))
})

test_that("overTimePeriods groups many values into balanced labelled periods", {
  env <- app_env("tallOverTime.R")
  ax <- env$overTimePeriods(make_docs(1951:2000), "year")
  expect_equal(nrow(ax$periods), 10)
  expect_true(ax$bucketed)
  expect_equal(as.character(ax$periods$Period[1]), "1951–1955")
  expect_equal(sum(ax$periods$Documents), 50)
  ax3 <- env$overTimePeriods(make_docs(c(1, 2, 3, 4)), "year", nPeriods = 2)
  expect_equal(as.character(ax3$periods$Period), c("1–2", "3–4"))
  # never more periods than values
  expect_equal(nrow(env$overTimePeriods(make_docs(c(1, 2)), "year", 5)$periods), 2)
})

test_that("overTimePeriods prefers the date aggregation and refuses what it cannot order", {
  env <- app_env("tallOverTime.R")
  x <- make_docs(c("2020-03-01", "2020-01-15", "2021-07-01"))
  x$time_agg <- substr(x$year, 1, 7)
  ax <- env$overTimePeriods(x, "year")
  expect_equal(ax$source, "time_agg")
  expect_equal(as.character(ax$periods$Period), c("2020-01", "2020-03", "2021-07"))
  expect_error(env$overTimePeriods(x, ""), "needs a Time variable")
  bad <- make_docs(c("a", "b"))
  expect_error(env$overTimePeriods(bad, "year"), "neither a date nor a number")
  expect_error(env$overTimePeriods(make_docs(c(NA_real_, NA_real_)), "year"), "no axis")
})

overtime_corpus <- function() {
  set.seed(11)
  docs <- data.frame(doc_id = paste0("d", 1:9),
                     year = rep(c(2001, 2002, 2003), each = 3))
  do.call(rbind, lapply(seq_len(nrow(docs)), function(i) {
    n <- 20 + 10 * i
    data.frame(
      doc_id = docs$doc_id[i], year = docs$year[i],
      paragraph_id = 1L, sentence_id = rep(1:2, length.out = n),
      sentence = "s", token_id = as.character(seq_len(n)),
      token = sample(c("hotel", "room", "staff", "good", "bad", "clean",
                       "dirty", "great", "awful", "nice"), n, TRUE),
      upos = sample(c("NOUN", "ADJ", "VERB", "PUNCT"), n, TRUE),
      docSelected = TRUE, POSSelected = TRUE, stringsAsFactors = FALSE
    )
  })) |> transform(lemma = token)
}

test_that("Vocabulary over Time equals the Overview run on each period", {
  env <- app_env("tallOverTime.R")
  env$valueBoxesIndices <- app_env("tallOverview.R")$valueBoxesIndices
  x <- overtime_corpus()
  ax <- env$overTimePeriods(x, "year")
  v <- env$overTimeVocabulary(x, ax)
  expect_equal(as.character(v$Period), c("2001", "2002", "2003"))
  expect_equal(v$Documents, c(3, 3, 3))
  ref <- suppressWarnings(env$valueBoxesIndices(x[x$year == 2002, ]))
  expect_equal(v$Tokens[2], ref$nTokens)
  expect_equal(v$`Yule's K`[2], ref$yule_k)
  expect_equal(v$`TTR (%)`[2], ref$TTR)
  expect_equal(sum(v$Tokens), nrow(x[x$upos != "PUNCT", ]))
  skip_if_not_installed("plotly")
  expect_s3_class(env$overTimeVocabPlot(v, "TTR (%)"), "plotly")
})
