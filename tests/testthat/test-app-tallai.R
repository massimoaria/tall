test_that("each analysis panel gets its own TALL AI prompt", {
  env <- app_env("tallAI.R")
  prompt <- function(tab) env$tallAiPrompts(list(), tab)

  expect_match(prompt("d_polDet"), "Sentiment Polarity")
  expect_no_match(prompt("d_polDet"), "Latent Dirichlet")
  expect_match(prompt("d_emo"), "Emotion analysis")
  expect_match(prompt("w_reinclustering"), "Reinert")
  expect_match(prompt("unknown_tab"), "created with")
})
