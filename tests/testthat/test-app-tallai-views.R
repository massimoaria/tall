ai_env <- function() {
  env <- app_env("tallAI.R")
  app_source(env, "tallOverTime.R")
  env$is_online <- function() TRUE
  env
}

ai_axis <- function() {
  list(
    periods = data.frame(Period = c("2000", "2001"), Documents = c(4, 5)),
    source = "numeric", time_var = "year", bucketed = FALSE, n_values = 2, n_undated = 0
  )
}

ai_values <- function(...) {
  c(list(geminiAPI = TRUE, Chrome_url = "chrome", generalTerm = "lemma",
         corpus_description = "", gemini_api_model = "m", gemini_output_size = "s"), list(...))
}

test_that("each new view has its own TALL AI prompt and field", {
  env <- ai_env()
  for (tab in c("ot_vocabulary", "ot_sentiment", "ot_keyness", "ot_evolution", "d_aspect")) {
    p <- env$tallAiPrompts(list(), tab)
    expect_match(p, "^You are TALL AI")
    expect_false(grepl("Provide an interpretation of this plot", p, fixed = TRUE), info = tab)
  }
  expect_match(env$tallAiPrompts(list(), "ot_keyness"), "previous period")
  expect_match(env$tallAiPrompts(list(), "d_aspect"), "Aspect-Based Sentiment")
})

test_that("the prompt carries the view's results as text", {
  env <- ai_env()
  vals <- ai_values(
    otVocab = list(axis = ai_axis(), table = data.frame(Period = c("2000", "2001"), Tokens = c(120, 340), `Yule's K` = c(80.5, 95.25), check.names = FALSE)),
    otKey = list(
      axis = ai_axis(), mode = "previous", top_n = 20, thin = "2000",
      shape = data.frame(Period = "2001", `Compared with` = "2000", Documents = 5, check.names = FALSE),
      keyness = data.frame(Period = rep("2001", 12), `Compared with` = "2000", token = paste0("w", 1:12),
                           G2 = 12:1, type = "type", check.names = FALSE)
    ),
    aspectSent = list(aspects = data.frame(aspect = c("staff", "room"), mentions = c(9, 4), score = c(0.8, -0.5)))
  )
  pv <- env$geminiPrepare(vals, "ot_vocabulary", "", "params. ", list())
  expect_equal(pv$field, "otVocabGemini")
  expect_null(pv$image)
  expect_match(pv$prompt, "Vocabulary over Time")
  expect_match(pv$prompt, "Period=2001, Tokens=340, Yule's K=95.25", fixed = TRUE)
  expect_match(pv$prompt, "2 periods from the numeric variable", fixed = TRUE)

  pk <- env$geminiPrepare(vals, "ot_keyness", "", "", list())
  expect_match(pk$prompt, "token=w10", fixed = TRUE)
  expect_false(grepl("token=w11", pk$prompt, fixed = TRUE)) # top 10 per period
  expect_match(pk$prompt, "fewer than 5 documents: 2000")

  pa <- env$geminiPrepare(vals, "d_aspect", "", "", list())
  expect_equal(pa$field, "aspectGemini")
  expect_match(pa$prompt, "aspect=staff, mentions=9, score=0.8", fixed = TRUE)

  # the parameter sentence of the editable box
  expect_match(env$geminiParameterPrompt(vals, "ot_keyness", list()), "against: the previous period. The 20 terms")
})
