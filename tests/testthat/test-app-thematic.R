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
