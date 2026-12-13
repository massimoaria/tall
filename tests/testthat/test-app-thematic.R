test_that("a thematic map cluster with tied top words is one row", {
  env <- app_source(app_env("tallVisualization.R"), "tallNetwork.R")
  env$LemmaSelection <- function(x) x
  env$network <- function(...) {
    list(
      nodes = data.frame(
        id = 1:5,
        label = c("room", "bed", "view", "staff", "desk"),
        value = c(10, 10, 4, 8, 3), # "room" and "bed" tie in cluster 1
        group = c(1, 1, 1, 2, 2), color = c("red", "red", "red", "blue", "blue")
      ),
      edges = data.frame(
        from = c(1, 1, 4, 4), to = c(2, 4, 5, 3),
        group_from = c(1, 1, 2, 2), group_to = c(1, 2, 2, 1),
        sC = c(0.5, 0.2, 0.4, 0.2)
      )
    )
  }
  res <- env$tallThematicmap(data.frame(docSelected = TRUE), n.labels = 1)
  expect_equal(nrow(res$df), 2)
  expect_equal(sort(res$df$rcentrality), c(1.5, 1.5))
  # node statistics reach the Words table
  expect_equal(res$df_lab$Degree[res$df_lab$Words == "room"], 2)
  expect_equal(res$df_lab$Degree[res$df_lab$Words == "staff"], 3)
  expect_equal(res$stats$graph$Value[res$stats$graph$Statistic == "Links"], 4)
})

tm_corpus <- function() {
  set.seed(5)
  w <- c(paste0("a", 1:12), paste0("b", 1:12), paste0("c", 1:12))
  do.call(rbind, lapply(1:60, function(d) {
    grp <- c("a", "b", "c")[(d - 1) %% 3 + 1]
    lem <- c(sample(w[startsWith(w, grp)], 25, TRUE), sample(w, 5, TRUE))
    data.frame(doc_id = sprintf("d%02d", d), paragraph_id = 1L, sentence_id = rep(1:3, each = 10),
               lemma = lem, token = lem, upos = "NOUN", POSSelected = TRUE, docSelected = TRUE)
  }))
}

test_that("the thematic map tooltip lists every word of the cluster", {
  skip_if_not_installed("strucchange")
  env <- app_env("tallVisualization.R")
  for (f in c("tallUtils.R", "tallOverview.R", "tallNetwork.R", "tallOverTime.R")) app_source(env, f)
  tm <- env$tallThematicmap(tm_corpus(), n = 36)
  expect_equal(sum(tm$df$n_words), nrow(tm$net$nodes))
  tip <- env$tmTooltip(tm$df)
  biggest <- which.max(tm$df$n_words)
  words <- tm$net$nodes$label[tm$net$nodes$group == tm$df$groups[biggest]]
  expect_true(all(vapply(words, function(w) grepl(paste0(w, "\u00a0("), tip[biggest], fixed = TRUE), logical(1))))
  expect_match(tip[biggest], "Centrality .* Density .* Frequency")
})

test_that("documents get a fuzzy membership to the themes", {
  skip_if_not_installed("strucchange")
  env <- app_env("tallVisualization.R")
  for (f in c("tallUtils.R", "tallOverview.R", "tallNetwork.R", "tallOverTime.R")) app_source(env, f)
  x <- tm_corpus()
  tm <- env$tallThematicmap(x, n = 36)
  dc <- env$tmDocumentClusters(x, tm, n = 36)
  expect_equal(nrow(dc), 60)
  expect_true(all(dc$Membership >= dc$Membership_2, na.rm = TRUE))
  expect_true(all(dc$Membership >= 1 / length(unique(tm$net$nodes$group)) - 1e-9))
  expect_true(all(dc$Assigned[dc$Membership < 0.5] == "n.a."))
  # the planted groups: documents of the same group mostly share a theme
  grp <- c("a", "b", "c")[(as.integer(sub("d", "", dc$doc_id)) - 1) %% 3 + 1]
  purity <- mean(tapply(dc$Cluster_1, grp, function(v) max(table(v)) / length(v)))
  expect_gt(purity, 0.8)
})

test_that("a link-weight curve without a break prunes nothing instead of failing", {
  skip_if_not_installed("strucchange")
  env <- app_env("tallVisualization.R")
  for (f in c("tallUtils.R", "tallOverview.R", "tallNetwork.R", "tallOverTime.R")) app_source(env, f)
  # breakpoints() finds no break (NA): seen on Linux for some corpora
  local_mocked_bindings(breakpoints = function(...) list(breakpoints = NA), .package = "strucchange")
  tm <- env$tallThematicmap(tm_corpus(), n = 36)
  expect_true(nrow(tm$net$nodes) > 0)
  expect_true(nrow(tm$net$edges) > 0)
})
