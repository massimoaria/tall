sentiment_env <- function() {
  env <- app_env("tallSentiment.R")
  sys.source(testthat::test_path("..", "..", "inst", "tall", "tallOverTime.R"), envir = env)
  env$loadSentimentLanguage <- function(language) {
    lex <- data.frame(
      Word = c("good", "great", "nice", "clean", "bad", "awful", "dirty"),
      sentiment = c(1, 1, 1, 1, -1, -1, -1),
      lexicon = "huliu"
    )
    attr(lex, "amplifiers") <- "very"
    attr(lex, "de_amplifiers") <- "slightly"
    attr(lex, "negators") <- "not"
    lex
  }
  env$loadEmotionLexicon <- function(language) {
    data.frame(
      Word = c("good", "great", "awful", "dirty"),
      anger = c(0, 0, 1, 1), anticipation = c(1, 0, 0, 0),
      disgust = c(0, 0, 1, 1), fear = c(0, 0, 1, 0), joy = c(1, 1, 0, 0),
      sadness = c(0, 0, 1, 0), surprise = c(0, 1, 0, 0), trust = c(1, 1, 0, 0)
    )
  }
  env
}

sentiment_corpus <- function() {
  set.seed(21)
  do.call(rbind, lapply(1:12, function(i) {
    n <- 15 + i
    data.frame(
      doc_id = sprintf("d%02d", i), year = 2000 + (i - 1) %/% 4,
      paragraph_id = 1L, sentence_id = 1L, sentence = "s",
      token_id = as.character(seq_len(n)),
      lemma = sample(c("hotel", "room", "good", "great", "nice", "bad",
                       "awful", "dirty", "staff", "clean"), n, TRUE,
                     prob = c(3, 3, rep(1 + (i %% 3), 4), 1, 1, 3, 1)),
      upos = "NOUN", docSelected = i != 12, POSSelected = TRUE,
      stringsAsFactors = FALSE
    )
  })) |> transform(token = lemma)
}

test_that("Sentiment over Time summarises the Polarity Detection scores per period", {
  env <- sentiment_env()
  x <- sentiment_corpus()
  ax <- env$overTimePeriods(x, "year")
  res <- env$overTimeSentiment(x, ax, "english", "huliu")

  ref <- env$sentimentAnalysis(x[x$docSelected, ], "english", "huliu")$sent_overall
  ref$year <- 2000 + (as.integer(sub("d", "", ref$doc_id)) - 1) %/% 4
  expect_equal(res$periods$`Mean polarity`,
               as.numeric(tapply(ref$sentiment_polarity, ref$year, mean)))
  expect_equal(res$periods$Documents, c(4L, 4L, 3L))
  expect_true(all(res$periods$`Scored documents` <= res$periods$Documents))
  share <- tapply(res$classes$Share, res$classes$Period, sum)
  expect_equal(as.numeric(share), rep(100, 3))
  expect_equal(as.numeric(tapply(res$classes$Documents, res$classes$Period, sum)),
               res$periods$Documents)
  expect_equal(nrow(res$classes), 3 * 5)

  expect_equal(nrow(res$emotions), 3 * 8)
  expect_equal(as.numeric(tapply(res$emotions$Share, res$emotions$Period, sum)), rep(100, 3))
  expect_null(res$emotion_note)

  skip_if_not_installed("plotly")
  expect_s3_class(env$overTimePolarityPlot(res$periods), "plotly")
  expect_s3_class(env$overTimeClassesPlot(res$classes), "plotly")
  expect_s3_class(env$overTimeEmotionPlot(res$emotions, "Count"), "plotly")
})

test_that("Sentiment over Time keeps the polarity when there is no emotion lexicon", {
  env <- sentiment_env()
  env$loadEmotionLexicon <- function(language) NULL
  x <- sentiment_corpus()
  res <- env$overTimeSentiment(x, env$overTimePeriods(x, "year"))
  expect_equal(nrow(res$emotions), 0)
  expect_named(res$emotions, c("Period", "Emotion", "Count", "Share"))
  expect_match(res$emotion_note, "only the polarity")
  expect_equal(nrow(res$periods), 3)
  expect_error(env$overTimeSentiment(x, env$overTimePeriods(x, "year"), "wolof"),
               "no polarity lexicon")
})
