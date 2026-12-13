both_corpus <- function() {
  data.frame(
    doc_id = "d1", sentence_id = 1L,
    token = c("Migranti", "arrivano", "#rome", "profughi", "room"),
    lemma = c("migrante", "arrivare", "#rome", "profugo", "Room"),
    upos = c("NOUN", "VERB", "X", "NOUN", "NOUN"),
    POSSelected = TRUE, stringsAsFactors = FALSE
  )
}

test_that("Custom PoS with 'both' matches the lemma or the token", {
  env <- app_env("tallNLP.R")
  x <- both_corpus()
  lst <- data.frame(lemma = c("migrante", "#rome", "Migranti"), upos = c("PROPN", "HASH", "ADJ"))
  lem <- env$mergeCustomLists(x, lst, "lemma")
  expect_equal(lem$upos, c("PROPN", "VERB", "HASH", "NOUN", "NOUN"))
  tok <- env$mergeCustomLists(x, setNames(lst, c("token", "upos")), "token")
  expect_equal(tok$upos, c("ADJ", "VERB", "HASH", "NOUN", "NOUN"))
  expect_false(tok$POSSelected[3]) # HASH is not kept on token, as before
  both <- env$mergeCustomLists(x, lst, "both")
  # row 1 matches on lemma (PROPN) and token (ADJ): the lemma wins
  expect_equal(both$upos, c("PROPN", "VERB", "HASH", "NOUN", "NOUN"))
  expect_true(both$POSSelected[3])
  # idempotent: applying again starts from the original tags
  expect_equal(env$mergeCustomLists(both, lst, "both")$upos, both$upos)
  expect_equal(env$mergeCustomLists(both, NULL, "both")$upos, x$upos)
})

test_that("Synonyms with 'both' rewrite the lemma and the token column", {
  env <- app_env("tallNLP.R")
  x <- both_corpus()
  syn <- data.frame(target = "migrazione", upos = "NOUN", s1 = "migrante", s2 = "profughi")
  lem <- env$applySynonymsReplacement(x, syn, "lemma")
  expect_equal(lem$lemma[c(1, 4)], c("migrazione", "profugo"))
  expect_equal(lem$token[1], "Migranti")
  both <- env$applySynonymsReplacement(x, syn, "both")
  expect_equal(both$lemma[c(1, 4)], c("migrazione", "profugo"))
  expect_equal(both$token[c(1, 4)], c("Migranti", "migrazione"))
  expect_error(env$applySynonymsReplacement(x, syn, "stem"), "both")
})

test_that("the synonyms log keeps one entry per target", {
  env <- app_env("tallNLP.R")
  a <- data.frame(target = c("migrazione", "hotel"), upos = "NOUN",
                  s1 = c("migrante", "albergo"), s2 = c("profugo", NA))
  log <- env$synonymsLog(NULL, a)
  expect_equal(log$synonyms, c("migrante;profugo", "albergo"))
  b <- data.frame(target = "hotel", upos = "NOUN", s1 = "locanda")
  log <- env$synonymsLog(log, b)
  expect_equal(log$target, c("migrazione", "hotel"))
  expect_equal(log$synonyms[2], "locanda")
})

test_that("the synonyms log goes into the .tall file and comes back", {
  nlp <- app_env("tallNLP.R")
  utils_env <- app_env("tallUtils.R")
  log <- nlp$synonymsLog(NULL, data.frame(target = "hotel", upos = "NOUN", s1 = "albergo", s2 = "locanda"))
  f <- tempfile(fileext = ".tall")
  utils_env$saveTall(both_corpus(), NULL, "italian", "isdt", 2, "Synonyms", f, "lemma", "",
                     synonyms = log)
  e <- new.env()
  load(f, envir = e)
  expect_equal(nlp$readSynonymsLog(e$tallapp_synonyms), log)
  # an old file without the log, or a malformed object, gives NULL
  expect_null(nlp$readSynonymsLog(NULL))
  expect_null(nlp$readSynonymsLog(data.frame(a = 1)))
})
