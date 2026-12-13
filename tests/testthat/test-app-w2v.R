test_that("w2vTraining uses the method chosen in the UI", {
  skip_if_not_installed("word2vec")
  env <- app_env("tallEmbeddings.R")
  env$coresCPU <- function() 1L
  set.seed(1)
  w <- sample(c("hotel", "room", "clean", "staff", "nice", "view"), 400, replace = TRUE)
  x <- data.frame(
    doc_id = "d1", sentence_id = rep(1:40, each = 10),
    lemma = w, upos = "NOUN"
  )
  sg <- env$w2vTraining(x, term = "lemma", dim = 5, iter = 2, type = "skip-gram")
  cb <- env$w2vTraining(x, term = "lemma", dim = 5, iter = 2)
  expect_true(sg$control$skipgram)
  expect_false(cb$control$skipgram)
})
