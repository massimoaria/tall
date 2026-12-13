reader_corpus <- function() {
  data.frame(
    doc_id = "d1",
    paragraph_id = c(1, 1, 1, 1, 1, 2, 2, 2),
    sentence_id = c(1, 1, 1, 1, 1, 2, 2, 2),
    term_id = c(1:5, 1:3),
    token = c("The", "front", "desk", "was", "<rude>", "Desk", "is", "fine"),
    lemma = c("the", "front", "desk", "be", "<rude>", "desk", "be", "fine"),
    sentence = c(rep("The  front desk was <rude>", 5), rep("Desk is fine", 3)),
    stringsAsFactors = FALSE
  )
}

test_that("the reader prints the original sentences with the hits marked", {
  env <- app_env("tallUtils.R")
  r <- env$documentReader(reader_corpus(), "d1", "desk", term = "lemma")
  expect_equal(r$n_hits, 2)
  expect_equal(r$n_tokens, 8)
  expect_match(r$html, "The  front <mark[^>]*>desk</mark> was &lt;rude&gt;", perl = TRUE)
  expect_match(r$html, "<mark[^>]*>Desk</mark> is fine")
  expect_equal(lengths(regmatches(r$html, gregexpr("<p ", r$html))), 2)
  # case-sensitive on the token column
  expect_equal(env$documentReader(reader_corpus(), "d1", "Desk", "token", TRUE)$n_hits, 1)
  # a multi-word query marks the run, not the isolated word
  mw <- env$documentReader(reader_corpus(), "d1", "front desk")
  expect_equal(mw$n_hits, 2)
  expect_match(mw$html, "<mark[^>]*>front</mark> <mark[^>]*>desk</mark>")
  # plain reader and fall-back without sentence text
  expect_equal(env$documentReader(reader_corpus(), "d1")$n_hits, 0)
  nos <- reader_corpus()
  nos$sentence <- NULL
  expect_match(env$documentReader(nos, "d1", "fine")$html, "is <mark[^>]*>fine</mark>")
  expect_null(env$documentReader(reader_corpus(), "zz"))
})
