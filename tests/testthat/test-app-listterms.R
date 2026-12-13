test_that("list terms are normalised only when that makes them match", {
  env <- app_env("tallNLP.R")
  vocab <- c("room", "don't", "Rome")
  expect_equal(
    env$normalizeListTerms(c("Room ", "don’t", "Rome", "ROME", "suite"), vocab),
    c("room", "don't", "Rome", "ROME", "suite")
  )
})

test_that("mergeCustomLists retags terms written with case or spaces", {
  env <- app_env("tallNLP.R")
  df <- data.frame(
    lemma = c("room", "be", "clean", "room"),
    upos = c("NOUN", "AUX", "ADJ", "NOUN")
  )
  lists <- data.frame(lemma = c("Room ", "room"), upos = c("propn", "PROPN"))
  out <- env$mergeCustomLists(df, lists, term = "lemma")
  expect_equal(nrow(out), 4) # the repeated term does not duplicate tokens
  expect_equal(out$upos, c("PROPN", "AUX", "ADJ", "PROPN"))
})

test_that("synonyms match terms written with spaces or curly quotes", {
  env <- app_env("tallNLP.R")
  df <- data.frame(lemma = c("hotel", "don't", "inn"), upos = "NOUN")
  syn <- data.frame(target = c("hotel", "do not"), upos = c("NOUN", "VERB"),
                    s1 = c(" Inn", "don’t"))
  out <- env$applySynonymsReplacement(df, syn, term_type = "lemma")
  expect_equal(out$lemma, c("hotel", "do not", "hotel"))
})
