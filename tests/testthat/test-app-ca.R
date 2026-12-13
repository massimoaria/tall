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
  pct <- round(res$ca$inertiaPct, 2)
  expect_equal(layout$xaxis$title, paste0("Dim 3 (", pct[3], "%)"))
  expect_equal(layout$yaxis$title, paste0("Dim 4 (", pct[4], "%)"))
})

test_that("CA explained inertia is the share of the squared singular values", {
  skip_if_not_installed("ca")
  env <- app_env("tallNetwork.R")
  set.seed(5)
  words <- paste0("w", 1:30)
  x <- do.call(rbind, lapply(1:10, function(d) {
    data.frame(doc_id = paste0("d", d), lemma = sample(words, 120, TRUE,
                                                       prob = runif(30)^3),
               upos = "NOUN", POSSelected = TRUE, docSelected = TRUE)
  }))
  res <- env$wordCA(x, n = 30, term = "lemma", group = "Documents")

  # total inertia of the table = chi-square / grand total
  mat <- as.matrix(table(x$doc_id, x$lemma))
  total <- suppressWarnings(chisq.test(mat)$statistic) / sum(mat)
  expect_equal(sum(res$ca$eig), unname(total), tolerance = 1e-8)
  expect_equal(res$ca$eig, res$ca$sv^2)
  expect_equal(sum(res$ca$inertiaPct), 100)
  expect_false(is.unsorted(rev(res$ca$inertiaPct)))
})
