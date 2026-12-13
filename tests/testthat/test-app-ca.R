test_that("CA axis titles show the inertia of the plotted dimensions", {
  skip_if_not_installed("plotly")
  skip_if_not_installed("ca")
  skip_if_not_installed("tibble")
  suppressPackageStartupMessages({
    library(ggplot2)
    library(plotly)
    library(tibble)
    library(ca)
  })
  env <- app_env("tallNetwork.R")
  set.seed(3)
  words <- paste0("w", 1:40)
  x <- do.call(rbind, lapply(1:12, function(d) {
    data.frame(doc_id = paste0("d", d), lemma = sample(words, 150, TRUE,
                                                       prob = runif(40)^3),
               upos = "NOUN", POSSelected = TRUE, docSelected = TRUE)
  }))
  res <- env$wordCA(x, n = 40, term = "lemma", group = "Documents")
  res <- env$caClustering(res, nclusters = 1, nDim = 4, lim.contr = 2)

  fig <- env$ca2plotly(res, dimX = 3, dimY = 4, topWordPlot = 40, topDocPlot = 5,
                       labelsize = 10, size = 5, lim.contr = 2)
  layout <- plotly::plotly_build(fig)$x$layout
  pct <- round(res$ca$eigCorrectedNorm, 2)
  expect_equal(layout$xaxis$title, paste0("Dim 3 (", pct[3], "%)"))
  expect_equal(layout$yaxis$title, paste0("Dim 4 (", pct[4], "%)"))
})
