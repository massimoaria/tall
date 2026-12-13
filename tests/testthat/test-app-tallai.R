test_that("each analysis panel gets its own TALL AI prompt", {
  env <- app_env("tallAI.R")
  prompt <- function(tab) env$tallAiPrompts(list(), tab)

  expect_match(prompt("d_polDet"), "Sentiment Polarity")
  expect_no_match(prompt("d_polDet"), "Latent Dirichlet")
  expect_match(prompt("d_emo"), "Emotion analysis")
  expect_match(prompt("w_reinclustering"), "Reinert")
  expect_match(prompt("unknown_tab"), "created with")
})

test_that("merge_df_to_string sends unpadded numbers and every column", {
  env <- app_env("tallAI.R")

  two <- data.frame(Description = c("Documents", "TTR (%)"), Values = c(444, 12.3456))
  expect_identical(env$merge_df_to_string(two), "Documents: 444; TTR (%): 12.346")

  svo <- data.frame(
    subject = c("it", "we"), verb = c("be", "have"),
    object = c("good", ""), freq = c(10L, 3L)
  )
  expect_identical(
    env$merge_df_to_string(svo),
    "subject=it, verb=be, object=good, freq=10; subject=we, verb=have, object=, freq=3"
  )
})
