kwic_corpus <- function() {
  lemma <- c("the", "hotel", "room", "be", "clean", ".",
             "my", "room", "be", "small", ".",
             "a", "hotel", "room", "with", "view", ".")
  n <- length(lemma)
  data.frame(
    doc_id = "doc1", paragraph_id = 1L,
    sentence_id = rep(1:3, c(6, 5, 6)), term_id = seq_len(n), token_id = seq_len(n),
    token = lemma, lemma = lemma,
    upos = c("DET", "NOUN", "NOUN", "AUX", "ADJ", "PUNCT",
             "PRON", "NOUN", "AUX", "ADJ", "PUNCT",
             "DET", "NOUN", "NOUN", "ADP", "NOUN", "PUNCT"),
    start = seq_len(n) * 10L, end = seq_len(n) * 10L + 5L,
    POSSelected = TRUE, docSelected = TRUE, stringsAsFactors = FALSE
  )
}

merge_hotel_room <- function(x, env) {
  stats <- data.frame(keyword = "hotel room", ngram = 2L, freq = 2L, stringsAsFactors = FALSE)
  rake <- list(stats = stats, dfMW = process_multiwords_fast(x, stats, term = "lemma"))
  env$applyRake(x, rake, row_sel = 1, term = "lemma")
}

test_that("KWIC on a merged corpus equals KWIC on the corpus before Multi-Word", {
  nlp <- app_env("tallNLP.R")
  coll <- app_env("collocation.R")
  x <- kwic_corpus()
  merged <- merge_hotel_room(x, nlp)
  expect_true("MULTIWORD" %in% merged$upos) # the merge is there

  colloc <- function(df) {
    coll$calculateCollocates(df, term_col = "lemma", query = "room",
                             case_sensitive = FALSE, left_span = 3,
                             right_span = 3, min_freq = 1)
  }
  expect_equal(colloc(nlp$withoutMultiwords(merged)), colloc(x))
  # Without restoring, "room" inside "hotel room" is not found as written
  expect_false(isTRUE(all.equal(colloc(merged), colloc(x))))
})

test_that("withoutMultiwords leaves an unmerged corpus untouched", {
  nlp <- app_env("tallNLP.R")
  x <- kwic_corpus()
  expect_identical(nlp$withoutMultiwords(x), x)
})

test_that("the KWIC distribution counts every occurrence, merged or not", {
  nlp <- app_env("tallNLP.R")
  coll <- app_env("collocation.R")
  x <- kwic_corpus()
  merged <- merge_hotel_room(x, nlp)
  dist <- function(df) {
    coll$calculatePlotDistribution(df, term_col = "lemma", query = "room",
                                   case_sensitive = FALSE)
  }
  expect_equal(dist(nlp$withoutMultiwords(merged)), dist(x))
})

test_that("KWIC hit positions are counted on the same tokens as the length", {
  coll <- app_env("collocation.R")
  df <- data.frame(
    doc_id = "d1", docSelected = TRUE,
    lemma = c("a", ",", "b", ",", "c", ",", "room", ".", "d", "room", "."),
    upos = c("NOUN", "PUNCT", "NOUN", "PUNCT", "NOUN", "PUNCT", "NOUN",
             "PUNCT", "NOUN", "NOUN", "PUNCT")
  )
  res <- coll$calculatePlotDistribution(df, "lemma", "room", FALSE)
  expect_equal(res$doc_length, 6)
  expect_equal(res$hit_positions[[1]], c(4L, 6L))
  expect_true(all(res$hit_positions[[1]] <= res$doc_length))
})
