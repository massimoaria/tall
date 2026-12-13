test_that("Yule's K uses the number of tokens as M1", {
  env <- app_env("tallOverview.R")
  # one document, tokens a a b c: N = 4, M2 = 2^2 + 1 + 1 = 6
  # K = 10^4 * (M2 - N) / N^2 = 10^4 * 2 / 16 = 1250
  x <- data.frame(
    doc_id = "d1", paragraph_id = 1L, sentence_id = 1L,
    sentence = "a a b c", token_id = as.character(1:4),
    token = c("a", "a", "b", "c"), lemma = c("a", "a", "b", "c"),
    upos = "NOUN", docSelected = TRUE, POSSelected = TRUE
  )
  vb <- suppressWarnings(env$valueBoxesIndices(x))
  expect_equal(vb$yule_k, 1250)
})
