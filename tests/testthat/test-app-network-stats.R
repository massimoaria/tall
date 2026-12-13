test_that("networkStats matches igraph on a known unweighted graph", {
  env <- app_env("tallNetwork.R")
  # two triangles joined by one bridge (3-4), plus an isolated node 7
  nodes <- data.frame(id = 1:7, group = c(1, 1, 1, 2, 2, 2, 3))
  edges <- data.frame(from = c(1, 1, 2, 3, 4, 4, 5), to = c(2, 3, 3, 4, 5, 6, 6),
                      value = c(9, 1, 1, 5, 1, 1, 1))
  st <- env$networkStats(nodes, edges)
  v <- setNames(st$graph$Value, st$graph$Statistic)
  expect_equal(unname(v[c("Nodes", "Links", "Communities")]), c(7, 7, 3))
  expect_equal(unname(v["Density"]), 7 / 21)
  expect_equal(unname(v["Diameter"]), 3)
  expect_equal(unname(v["Transitivity"]), 6 / 10) # 2 triangles * 3 / 10 connected triples
  g <- igraph::graph_from_edgelist(cbind(edges$from, edges$to), directed = FALSE)
  g <- igraph::add_vertices(g, 7 - igraph::vcount(g))
  expect_equal(unname(v["Mean distance"]), igraph::mean_distance(g, unconnected = TRUE))
  expect_equal(unname(v["Modularity"]), igraph::modularity(g, nodes$group))

  expect_equal(st$nodes$Degree, c(2, 2, 3, 3, 2, 2, 0))
  expect_equal(st$nodes$Betweenness, c(0, 0, 6, 6, 0, 0, 0))
  expect_equal(st$nodes$Closeness[1:6], as.numeric(igraph::closeness(g, normalized = TRUE))[1:6])
  expect_true(is.na(st$nodes$Closeness[7]))
  expect_equal(sum(st$nodes$PageRank), 1)
  # the link weights (value) are ignored
  edges$weight <- edges$value
  expect_equal(env$networkStats(nodes, edges)$nodes, st$nodes)
})

test_that("networkStats copes with a network without links", {
  env <- app_env("tallNetwork.R")
  st <- env$networkStats(data.frame(id = 1:2, group = 1:2),
                         data.frame(from = integer(0), to = integer(0)))
  v <- setNames(st$graph$Value, st$graph$Statistic)
  expect_equal(unname(v["Links"]), 0)
  expect_true(is.na(v["Modularity"]))
  expect_equal(st$nodes$Degree, c(0L, 0L))
  skip_if_not_installed("shiny")
  expect_s3_class(env$networkStatsTiles(st), "shiny.tag")
})
