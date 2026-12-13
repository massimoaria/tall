## A hand-built UD parse:
##  a/1  The young researcher wrote a long paper .
##  a/2  She said that data matter .
##  b/3  Cats sleep .
ud_parse <- function() {
  data.frame(
    doc_id = c(rep("a", 14), rep("b", 3)),
    sent_id = c(rep(1L, 8), rep(2L, 6), rep(3L, 3)),
    token_id = c(1:8, 1:6, 1:3),
    head = c(3, 3, 4, 0, 7, 7, 4, 4, 2, 0, 5, 5, 2, 2, 2, 0, 2),
    dep_rel = c("det", "amod", "nsubj", "root", "det", "amod", "obj", "punct",
                "nsubj", "root", "mark", "nsubj", "ccomp", "punct",
                "nsubj", "root", "punct"),
    upos = c("DET", "ADJ", "NOUN", "VERB", "DET", "ADJ", "NOUN", "PUNCT",
             "PRON", "VERB", "SCONJ", "NOUN", "VERB", "PUNCT",
             "NOUN", "VERB", "PUNCT"),
    lemma = c("the", "young", "researcher", "write", "a", "long", "paper", ".",
              "she", "say", "that", "datum", "matter", ".",
              "cat", "sleep", "."),
    stringsAsFactors = FALSE
  )
}

test_that("compute_syntactic_complexity measures each document's trees", {
  x <- ud_parse()
  r <- compute_syntactic_complexity(x$doc_id, x$sent_id, x$token_id, as.integer(x$head), x$dep_rel, x$upos)
  expect_s3_class(r, "data.frame")
  expect_setequal(r$doc_id, c("a", "b"))
  a <- r[r$doc_id == "a", ]
  b <- r[r$doc_id == "b", ]
  expect_equal(a$n_sentences, 2)
  expect_equal(a$mean_sent_length, 6)          # 7 and 5 tokens, punctuation left out
  expect_equal(a$mean_tree_depth, 3)
  expect_equal(a$max_tree_depth, 3)
  expect_equal(a$mean_dep_distance, (14 / 7 + 11 / 5) / 2)
  expect_equal(a$mean_clauses_per_sent, 1.5)   # the ccomp opens a second clause
  expect_equal(a$mean_subordinate, 0.5)
  expect_equal(a$subordination_ratio, 1 / 3)
  expect_equal(a$mean_branching_factor, (7 / 3 + 5 / 2) / 2)
  expect_equal(b$mean_sent_length, 2)
  expect_equal(b$mean_tree_depth, 2)
  expect_equal(b$mean_dep_distance, 1)
  expect_equal(b$subordination_ratio, 0)
})

test_that("extract_svo_triplets pairs subjects with objects and keeps intransitives", {
  x <- ud_parse()
  r <- extract_svo_triplets(x$sent_id, x$token_id, as.integer(x$head), x$dep_rel, x$upos, x$lemma)
  key <- paste(r$subject, r$verb, r$object, r$rel_type, sep = "|")
  expect_setequal(key, c(
    "researcher|write|paper|nsubj + obj",
    "she|say|matter|nsubj + ccomp",
    "datum|matter||nsubj",
    "cat|sleep||nsubj"
  ))
  # the terms come from the column passed in
  tok <- extract_svo_triplets(x$sent_id, x$token_id, as.integer(x$head), x$dep_rel, x$upos, toupper(x$lemma))
  expect_true("CAT" %in% tok$subject)
  # a verb without a subject gives nothing
  none <- extract_svo_triplets(1L, 1L, 0L, "root", "VERB", "go")
  expect_equal(nrow(none), 0)
})

test_that("extract_noun_phrases follows modifiers, case markers, length and gap limits", {
  x <- ud_parse()
  r <- extract_noun_phrases(x$sent_id, x$token_id, as.integer(x$head), x$dep_rel, x$upos, x$lemma)
  expect_setequal(r$keyword, c("young researcher", "long paper"))
  expect_true(all(r$ngram == 2))
  # determiners are not modifiers; a noun with none is not a phrase
  expect_false(any(grepl("the|cat", r$keyword)))
  expect_equal(nrow(extract_noun_phrases(x$sent_id, x$token_id, as.integer(x$head), x$dep_rel, x$upos, x$lemma, ngram_max = 1L)), 0)

  # "rate of growth": an nmod brings its preposition
  np <- extract_noun_phrases(rep(1L, 3), 1:3, c(0L, 3L, 1L), c("root", "case", "nmod"),
                             c("NOUN", "ADP", "NOUN"), c("rate", "of", "growth"))
  expect_equal(np$keyword, "rate of growth")
  expect_equal(np$ngram, 3L)

  # an adjective five positions away exceeds the default gap of 3
  far <- list(rep(1L, 6), 1:6, c(6L, 6L, 6L, 6L, 6L, 0L), c("amod", "det", "det", "det", "det", "root"),
              c("ADJ", "DET", "DET", "DET", "DET", "NOUN"), c("big", "x", "x", "x", "x", "house"))
  expect_equal(nrow(do.call(extract_noun_phrases, far)), 0)
  expect_equal(do.call(extract_noun_phrases, c(far, list(ngram_max = 5L, max_gap = 5L)))$keyword, "big house")
})
