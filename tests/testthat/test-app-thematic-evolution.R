te_env <- function() app_source(app_source(app_env("tallOverTime.R"), "tallNetwork.R"), "tallVisualization.R")

test_that("lineage reproduces example 2 of the paper", {
  env <- app_env("tallOverTime.R")
  A <- c(bibliometrics = .45, citation = .30, `h-index` = .25)
  B <- c(bibliometrics = .52, altmetrics = .48)
  l <- env$teLineage(A, B)
  expect_equal(round(unname(l), 2), c(0.45, 0.48, 0.47))
  expect_equal(unname(env$teLineage(B, A)["Iw"]), 0.52)
  expect_equal(unname(env$teLineage(A, B, alpha = 1)["L"]), unname(l["Iw"]))
  expect_equal(unname(env$teLineage(A, B, alpha = 0)["L"]), unname(l["Omega"]))
  expect_equal(unname(env$teLineage(A, c(x = 1))), c(0, 0, 0))
})

test_that("dual threshold reproduces example 1 of the paper", {
  env <- app_env("tallOverTime.R")
  r <- env$teDualThreshold(c(.42, .18, .09, .07, .03), .10, 2)
  expect_equal(r$index, 1:2)
  expect_equal(r$reason, c("both", "both"))
  r <- env$teDualThreshold(c(.42, .08, .07, .06, .03), .10, 2)
  expect_equal(r$index, 1:2)
  expect_equal(r$reason, c("both", "top-k"))
  expect_equal(env$teDualThreshold(c(.4, 0, 0), .10, 3)$index, 1)
  expect_equal(env$teDualThreshold(c(.42, .08, .07, .06, .03), .10, 0)$index, 1)
})

test_that("cluster PageRank lives on the theme's own subgraph", {
  env <- app_env("tallOverTime.R")
  e <- data.frame(a = c("a", "b"), b = c("b", "c"), w = c(1, 1))
  pr <- env$teClusterPagerank(c("a", "b", "c"), e)
  e_out <- rbind(e, data.frame(a = "a", b = "zzz", w = 5))
  expect_equal(env$teClusterPagerank(c("a", "b", "c"), e_out), pr)
  iso <- env$teClusterPagerank(c("a", "b", "x"), e)
  expect_gte(iso[["x"]], 0.05)
  expect_equal(unname(env$teClusterPagerank(c("p", "q", "r"), e)), rep(0.05, 3))
  heavy <- env$teClusterPagerank(c("a", "b", "c"), transform(e, w = c(1, 9)))
  expect_false(isTRUE(all.equal(heavy, pr)))
})

test_that("fuzzy membership rows sum to one and empty documents spread evenly", {
  env <- app_env("tallOverTime.R")
  u <- env$teFuzzyMembership(
    list(c(a = .6, b = .4), c(c = 1)),
    c(a = 2, b = 2, c = 1),
    list(d1 = "a", d2 = "c", d3 = c("a", "c"), d4 = character(0))
  )
  expect_equal(unname(rowSums(u)), rep(1, 4))
  expect_equal(unname(u["d4", ]), c(.5, .5))
  expect_equal(sum(u), 4)
  expect_true(u["d3", 1] > 0 && u["d3", 1] < 1)
})

test_that("patterns combine the roles of a theme", {
  env <- app_env("tallOverTime.R")
  ids <- c("s1", "s2", "s3", "t1", "t2", "t3")
  p <- env$teClassify(ids, c(1, 1, 1, 2, 2, 2), 2, c("s1", "s1", "s2"), c("t1", "t2", "t2"))
  expect_equal(p, c("Splitting", "Continuation", "Disappearance", "Continuation", "Merging", "Emergence"))
  m <- env$teClassify(c("a1", "a2", "m", "z1", "z2"), c(1, 1, 2, 3, 3), 3,
                      c("a1", "a2", "m", "m"), c("m", "m", "z1", "z2"))
  expect_equal(m[3], "Merging / Splitting")
})

test_that("pathways are maximal with the product of the lineages", {
  env <- app_env("tallOverTime.R")
  sizes <- c(A = 10, B = 20, C = 30, D = 40)
  p <- env$tePathways(c("A", "B", "A"), c("B", "C", "D"), c(.5, .4, .2), sizes)
  expect_setequal(p$Pathway, c("A → B → C", "A → D"))
  expect_equal(p$Strength[1], 0.2)
  expect_equal(p$`Cumulative size`[p$Pathway == "A → B → C"], 60)
  expect_equal(p$Length[p$Pathway == "A → B → C"], 3L)
})
