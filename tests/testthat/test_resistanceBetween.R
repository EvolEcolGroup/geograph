# small helper: a gGraph from an edge list (one row per edge) and its costs
make_test_graph <- function(from, to, cost, n = max(from, to)) {
  edge.list <- lapply(seq_len(n), function(i) {
    list(
      edges = c(to[from == i], from[to == i]),
      weights = c(cost[from == i], cost[to == i])
    )
  })
  names(edge.list) <- as.character(seq_len(n))
  new("gGraph",
    graph = new("graphNEL", nodes = names(edge.list), edgeL = edge.list),
    coords = data.frame(lon = seq_len(n), lat = 0),
    nodes.attr = data.frame(id = seq_len(n))
  )
}

test_that("resistances in series and in parallel follow the textbook rules", {
  chain <- make_test_graph(1:4, 2:5, c(1, 2, 3, 4))
  expect_equal(resistanceBetween(chain, "1", "5")[1, 1], 10)

  # two routes of cost 2 and 6 between nodes 1 and 4
  square <- make_test_graph(c(1, 1, 2, 3), c(2, 3, 4, 4), c(1, 3, 1, 3))
  expect_equal(resistanceBetween(square, "1", "4")[1, 1], 1 / (1 / 2 + 1 / 6))
})

test_that("known closed forms are recovered", {
  # cycle of 9 nodes: k (n - k) / n
  cycle <- make_test_graph(1:9, c(2:9, 1), rep(1, 9))
  res <- as.matrix(resistanceBetween(cycle, as.character(1:9)))
  expect_equal(unname(res[1, ]), (0:8) * (9 - 0:8) / 9)

  # complete graph of 6 nodes: 2 / n
  pairs <- utils::combn(6, 2)
  complete <- make_test_graph(pairs[1, ], pairs[2, ], rep(1, 15))
  expect_equal(as.vector(resistanceBetween(complete, as.character(1:6))), rep(1 / 3, 15))
})

test_that("results match the pseudo-inverse of the Laplacian, also over several blocks", {
  # a 25 x 12 lattice with unequal costs: 300 nodes, more than one block of 200
  id <- matrix(1:300, nrow = 25)
  from <- c(id[-25, ], id[, -12])
  to <- c(id[-1, ], id[, -1])
  cost <- 1 + (from * 7 + to * 3) %% 10
  lattice <- make_test_graph(from, to, cost)

  laplacian <- matrix(0, 300, 300)
  laplacian[cbind(from, to)] <- -1 / cost
  laplacian <- laplacian + t(laplacian)
  diag(laplacian) <- -rowSums(laplacian)
  # adding a constant makes the Laplacian invertible without changing distances
  inverse <- solve(laplacian + 1 / 300)
  expected <- outer(diag(inverse), diag(inverse), "+") - 2 * inverse

  res <- as.matrix(resistanceBetween(lattice, as.character(1:300)))
  expect_equal(unname(res), expected, tolerance = 1e-8)
})

test_that("resistance never exceeds the least-cost distance", {
  hgdp.sub <- hgdp[1:8]
  assign("worldgraph.40k", worldgraph.40k, envir = .GlobalEnv)
  res <- resistanceBetween(hgdp.sub)
  lcp <- gPath2dist(dijkstraBetween(hgdp.sub))
  expect_s3_class(res, "dist")
  expect_true(all(as.vector(res) <= as.vector(lcp) + 1e-8))
})

test_that("connected sets of two nodes work", {
  # nodes 4 and 5 form their own component
  two.sets <- make_test_graph(c(1, 2, 4), c(2, 3, 5), c(1, 1, 7))
  expect_equal(resistanceBetween(two.sets, "4", "5")[1, 1], 7)
  expect_error(resistanceBetween(two.sets, "1", "5"), "Not all nodes are connected")
})

test_that("order, duplicates and labels of the nodes are kept", {
  chain <- make_test_graph(1:4, 2:5, c(1, 2, 3, 4))
  res <- resistanceBetween(chain, from = c("3", "1", "1"), to = c("5", "3"))
  expect_equal(dimnames(res), list(c("3", "1", "1"), c("5", "3")))
  expect_equal(unname(res), rbind(c(7, 0), c(10, 3), c(10, 3)))
})

test_that("costs that have no resistance are refused", {
  free.edge <- make_test_graph(1:2, 2:3, c(0, 1))
  expect_error(resistanceBetween(free.edge, "1", "3"), "positive and finite")
})

test_that("groups give the average between minus half of the averages within", {
  id <- matrix(1:60, nrow = 10)
  from <- c(id[-10, ], id[, -6])
  to <- c(id[-1, ], id[, -1])
  lattice <- make_test_graph(from, to, 1 + (from * 7 + to * 3) %% 10)
  nodes <- as.matrix(resistanceBetween(lattice, as.character(1:60)))

  groups <- list(a = c("1", "2", "11"), b = c("11", "34"), c = "60", d = "7")
  res <- as.matrix(resistanceBetween(lattice, groups))
  expect_equal(rownames(res), names(groups))
  between <- function(g1, g2) mean(nodes[groups[[g1]], groups[[g2]]])
  expect_equal(res["a", "b"], between("a", "b") - between("a", "a") / 2 - between("b", "b") / 2)
  # groups of one node: the usual resistance distance
  expect_equal(res["c", "d"], nodes["60", "7"])
})

test_that("groups with the same nodes are at distance 0, and wrong groups are refused", {
  chain <- make_test_graph(1:4, 2:5, c(1, 2, 3, 4))
  res <- resistanceBetween(chain, list(a = c("1", "2"), b = c("2", "1"), c = "5"))
  expect_equal(as.matrix(res)["a", "b"], 0)
  expect_error(resistanceBetween(chain, list(a = "1")), "at least two groups")
  expect_error(resistanceBetween(chain, list(a = "1", b = character(0))), "at least one node")
  expect_error(resistanceBetween(chain, list(a = "1", b = "2"), to = "3"), "not used")
  expect_error(resistanceBetween(chain, list(a = "1", b = "99")), "not in x")
})
