## .shortestPaths() must return exactly what RBGL::sp.between() returns, one
## element per requested pair, in the requested order
spRef <- function(g, start, finish) {
  res <- suppressWarnings(RBGL::sp.between(g, start, finish))
  res[paste(start, finish, sep = ":")]
}

g10 <- getGraph(rawgraph.10k)
cc <- RBGL::connectedComp(g10)
big <- cc[[which.max(lengths(cc))]]

test_that(".shortestPaths matches sp.between from one start", {
  set.seed(2)
  st <- big[1]
  fin <- sample(setdiff(big, st), 200)
  expect_identical(.shortestPaths(g10, rep(st, 200), fin), spRef(g10, rep(st, 200), fin))
})

test_that(".shortestPaths matches sp.between pairwise and cross", {
  set.seed(3)
  s10 <- sample(big, 10)
  cmb <- utils::combn(10, 2)
  expect_identical(
    .shortestPaths(g10, s10[cmb[1, ]], s10[cmb[2, ]]),
    spRef(g10, s10[cmb[1, ]], s10[cmb[2, ]])
  )
  from <- s10[1:3]
  to <- s10[4:8]
  start <- rep(from, each = length(to))
  finish <- rep(to, times = length(from))
  expect_identical(.shortestPaths(g10, start, finish), spRef(g10, start, finish))
})

test_that(".shortestPaths handles start == finish and duplicated pairs", {
  st <- big[5]
  fin <- c(st, big[10], big[10], st)
  res <- .shortestPaths(g10, rep(st, 4), fin)
  expect_identical(res, spRef(g10, rep(st, 4), fin))
  expect_identical(names(res), paste(st, fin, sep = ":"))
  expect_identical(res[[1]]$path_detail, st)
  expect_true(is.na(res[[1]]$length))
  expect_identical(res[[2]], res[[3]])
})

test_that(".shortestPaths handles unreachable targets", {
  x <- worldgraph.10k[1:300]
  g <- getGraph(x)
  sets <- RBGL::connectedComp(g)
  sets <- sets[lengths(sets) > 1]
  st <- sets[[1]][1]
  fin <- c(sets[[2]][1], sets[[1]][2], sets[[2]][2])
  res <- .shortestPaths(g, rep(st, 3), fin)
  expect_identical(res, spRef(g, rep(st, 3), fin))
  expect_true(is.na(res[[1]]$path_detail))
})

test_that(".shortestPaths works on a directed graph", {
  et <- .edgeTable(g10)
  set.seed(4)
  keep <- et$from < et$to | runif(length(et$from)) < 0.7
  g <- .graphFromTable(graph::nodes(g10), et$from[keep], et$to[keep], et$w[keep] * runif(sum(keep)),
    edgemode = "directed"
  )
  st <- big[1]
  fin <- sample(setdiff(big, st), 100)
  res <- .shortestPaths(g, rep(st, 100), fin)
  expect_identical(res, spRef(g, rep(st, 100), fin))
  expect_true(any(grepl("->", names(unlist(lapply(res, `[[`, "length_detail"))))))
})

test_that("dijkstra functions return the same gPath as with sp.between", {
  hg <- hgdp[1:12]
  myGraph <- getGraph(worldgraph.40k)
  ref <- spRef(myGraph, rep("24988", 12), getNodes(hg))
  res <- dijkstraFrom(hg, "24988")
  expect_identical(unclass(res)[seq_along(res)], ref)

  nodes <- getNodes(hg)
  cmb <- utils::combn(length(nodes), 2)
  res <- dijkstraBetween(worldgraph.40k, nodes)
  ref <- spRef(myGraph, nodes[cmb[1, ]], nodes[cmb[2, ]])
  expect_identical(unclass(res)[seq_along(res)], ref)
})

test_that(".shortestDists matches .shortestPaths distances across shapes, directions, and edge cases", {
  pathDist <- function(p) vapply(p, function(e) sum(e$length_detail[[1]], na.rm = TRUE), numeric(1))

  set.seed(11)
  s10 <- sample(big, 10)

  ## one start -> many targets (rawgraph.10k has floating-point weights)
  st <- s10[1]
  fin <- s10[-1]
  expect_equal(
    .shortestDists(g10, rep(st, length(fin)), fin),
    pathDist(.shortestPaths(g10, rep(st, length(fin)), fin)),
    tolerance = 1e-12
  )

  ## pairwise and asymmetric-size cross (exercises symmetric flip path)
  cmb <- utils::combn(10, 2)
  expect_equal(
    .shortestDists(g10, s10[cmb[1, ]], s10[cmb[2, ]]),
    pathDist(.shortestPaths(g10, s10[cmb[1, ]], s10[cmb[2, ]])),
    tolerance = 1e-12
  )
  from <- s10[1:7]
  to <- s10[8:10]
  start <- rep(from, each = length(to))
  finish <- rep(to, times = length(from))
  expect_equal(
    .shortestDists(g10, start, finish),
    pathDist(.shortestPaths(g10, start, finish)),
    tolerance = 1e-12
  )

  ## start == finish and duplicated pairs
  fin2 <- c(st, s10[2], s10[2], st)
  d2 <- .shortestDists(g10, rep(st, 4), fin2)
  expect_equal(d2, pathDist(.shortestPaths(g10, rep(st, 4), fin2)), tolerance = 1e-12)
  expect_identical(unname(d2[c(1, 4)]), c(0, 0))

  ## unreachable targets return Inf
  x <- worldgraph.10k[1:300]
  g <- getGraph(x)
  sets <- RBGL::connectedComp(g)
  sets <- sets[lengths(sets) > 1]
  d_unreach <- .shortestDists(g, rep(sets[[1]][1], 2), c(sets[[2]][1], sets[[1]][2]))
  expect_identical(unname(d_unreach[1]), Inf)
  expect_true(is.finite(d_unreach[2]))

  ## directed graph with asymmetric weights (must NOT flip)
  et <- .edgeTable(g10)
  set.seed(12)
  keep <- et$from < et$to | runif(length(et$from)) < 0.7
  gd <- .graphFromTable(graph::nodes(g10), et$from[keep], et$to[keep],
    et$w[keep] * runif(sum(keep), 0.5, 2.0), edgemode = "directed"
  )
  d_dir <- .shortestDists(gd, start, finish)
  p_dir <- .shortestPaths(gd, start, finish)
  reachable <- !vapply(p_dir, function(e) is.na(e$path_detail[1]), logical(1))
  expect_equal(d_dir[reachable], pathDist(p_dir)[reachable], tolerance = 1e-12)
  expect_true(all(is.infinite(d_dir[!reachable])))

  ## undirected graph with asymmetric edge weights via setCosts(FUN) (must NOT flip)
  sq <- makeSquareGrid(n.lon = 4, n.lat = 4, lon.range = c(0, 3), lat.range = c(0, 3))
  sq <- suppressWarnings(setCosts(sq,
    node.values = seq_len(length(getNodes(sq))),
    method = "function",
    FUN = function(a, b) ifelse(b > a, 1, 5)
  ))
  s_asym <- rep(c("1", "2", "3", "4", "5"), each = 2)
  f_asym <- rep(c("15", "16"), times = 5)
  expect_equal(
    .shortestDists(getGraph(sq), s_asym, f_asym),
    pathDist(.shortestPaths(getGraph(sq), s_asym, f_asym)),
    tolerance = 1e-12
  )
  expect_false(identical(
    unname(.shortestDists(getGraph(sq), "1", "16")),
    unname(.shortestDists(getGraph(sq), "16", "1"))
  ))

  ## empty inputs
  expect_identical(.shortestDists(g10, character(0), character(0)), stats::setNames(numeric(0), character(0)))
})
