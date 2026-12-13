keyness_df <- function() {
  set.seed(1)
  words <- paste0("word", 1:60)
  g1 <- sample(words, 3000, replace = TRUE, prob = c(rep(5, 10), rep(1, 50)))
  g2 <- sample(words, 3000, replace = TRUE, prob = c(rep(1, 50), rep(5, 10)))
  data.frame(
    token = c(g1, g2), lemma = c(g1, g2), upos = "NOUN",
    keyness_group = rep(1:2, each = 3000), docSelected = TRUE
  )
}

test_that("Bonferroni keeps no more terms than the classic correction", {
  env <- app_env("keyness.R")
  run <- function(correction) {
    env$tall_keyness_analysis(
      keyness_df(), approach = "two_corpus", N = 100, min.char = 1,
      upos_list = "NOUN", term = "token", correction = correction
    )
  }
  classic <- suppressMessages(run("classic"))
  bonf <- suppressMessages(run("bonferroni"))

  expect_equal(bonf$correction, "bonferroni")
  expect_lte(nrow(bonf$results), nrow(classic$results))
  expect_true(all(bonf$results$token %in% classic$results$token))
  # The measures do not depend on the correction
  common <- intersect(bonf$results$token, classic$results$token)
  expect_equal(
    bonf$results$G2[match(common, bonf$results$token)],
    classic$results$G2[match(common, classic$results$token)]
  )
  # Every kept term is significant after p * n
  n <- nrow(keyness_df() %>% dplyr::distinct(token))
  expect_true(all(pmin(bonf$results$p * n, 1) <= .05 + 1e-4))
})

test_that("PMI is log2(p(x,y) / (p(x) p(y)))", {
  env <- app_env("keyness.R")
  res <- suppressMessages(env$tall_keyness_analysis(
    keyness_df(), approach = "two_corpus", N = 100, min.char = 1,
    upos_list = "NOUN", term = "token"
  ))$results
  N <- res$O11 + res$O12 + res$O21 + res$O22
  expected <- log2((res$O11 / N) / (((res$O11 + res$O12) / N) * ((res$O11 + res$O21) / N)))
  expect_equal(res$PMI, expected)
})

test_that("the bar plot draws each term once when there are fewer than 2N", {
  skip_if_not_installed("plotly")
  # The app attaches ggplot2; its plot code calls aes() unqualified
  suppressPackageStartupMessages(library(ggplot2))
  env <- app_env("keyness.R")
  tb <- data.frame(
    token = letters[1:5], G2 = c(9, 5, 1, -2, -7),
    type = c("type", "type", "type", "antitype", "antitype")
  )
  p <- env$plot_tall_keyness(tb, measure = "G2", N = 10)
  expect_equal(nrow(p$plot_ggplot_bar$data), 5)
  expect_false(anyDuplicated(as.character(p$plot_ggplot_bar$data$token)) > 0)

  p2 <- env$plot_tall_keyness(tb, measure = "G2", N = 2)
  expect_equal(as.character(p2$plot_ggplot_bar$data$token), c("a", "b", "d", "e"))
})

test_that("Bonferroni is the default correction", {
  env <- app_env("keyness.R")
  res <- suppressMessages(env$tall_keyness_analysis(
    keyness_df(), approach = "two_corpus", N = 100, min.char = 1,
    upos_list = "NOUN", term = "token"
  ))
  expect_equal(res$correction, "bonferroni")
})
