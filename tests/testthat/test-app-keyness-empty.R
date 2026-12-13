test_that("an empty keyness result is explained, with the group sizes", {
  env <- app_env("keyness.R")
  d <- data.frame(doc_id = c("a", "a", "b", "c", "d"), docSelected = c(TRUE, TRUE, TRUE, TRUE, FALSE),
                  keyness_group = c(1, 1, 2, 2, 1))
  m <- env$keynessEmptyMessage(d, "two_corpus", "bonferroni")
  expect_match(m, "different between the two groups with the Bonferroni correction")
  expect_match(m, "Group 1: 1 documents, Group 2: 2 documents", fixed = TRUE)
  expect_false(grepl("correction", env$keynessEmptyMessage(d, "reference_corpus", "none") |> sub(pattern = "less strict correction", replacement = "")))
})

test_that("two-corpus keyness uses raw counts: swapping the groups only flips the sign", {
  env <- app_env("keyness.R")
  set.seed(3)
  w <- c(paste0("alpha", 1:30), "rivers", "forest", "cities", "markets")
  g1 <- c(sample(w[1:30], 3000, TRUE), rep("rivers", 120), rep("forest", 60), rep("markets", 5))
  g2 <- c(sample(w[1:30], 1200, TRUE), rep("cities", 50), rep("markets", 40), rep("rivers", 10))
  d <- data.frame(lemma = c(g1, g2), upos = "NOUN", keyness_group = rep(1:2, c(length(g1), length(g2))))
  run <- function(x) {
    expect_no_warning(r <- suppressMessages(env$tall_keyness_analysis(
      x, "two_corpus", N = 100, min.char = 3, upos_list = "NOUN", term = "lemma", correction = "bonferroni"
    )))
    r
  }
  a <- run(d)
  b <- run(transform(d, keyness_group = 3 - keyness_group))
  expect_setequal(a$results$token, b$results$token)
  m <- match(a$results$token, b$results$token)
  expect_equal(a$results$G2, -b$results$G2[m], tolerance = 1e-6)
  # raw frequencies and the corpus sizes in the table
  riv <- a$results[a$results$token == "rivers", ]
  expect_equal(c(riv$O11, riv$O12), c(120, 10))
  expect_equal(c(a$corpus1_size, a$corpus2_size), c(length(g1), length(g2)))
  # a term absent from group 1 is counted 0 there, not 1
  expect_equal(a$results$O12[a$results$token == "cities"], 50)
  expect_true(a$results$G2[a$results$token == "cities"] < 0)
})
