test_that("dijkstra_between computes distances correctly", {
  # test the gData method
  # we take four locations from 4 different continents:
  # "AMERICA", "EUROPE", "CENTRAL_SOUTH_ASIA",  "AFRICA"
  hgdp.sub <- hgdp[c(24, 1, 13, 27), ]
  hgdp.between <- dijkstraBetween(hgdp.sub)
  dist.matrix <- gPath2dist(hgdp.between)
  # expect distance between South America and any other location to be
  # to be larger than any other distance
  expect_true(min(dist.matrix[1:3]) > max(dist.matrix[4:6]))

  # now test the same for the gGraph algorithm
  # we extract the nodes from the gData object
  graph.between <- dijkstraBetween(worldgraph.40k,
    from = hgdp.sub@nodes.id,
    to = hgdp.sub@nodes.id
  )
  graph.dist.matrix <- gPath2dist(graph.between)
  expect_true(identical(dist.matrix, graph.dist.matrix))
})


testthat::test_that("DijkstraFrom works on a connected graph", {
  max.set <- keepMaxConnectedSet(worldgraph.10k)
  isConnected(max.set)

  # Choose a start point within the graph space
  coords.max.set <- getCoords(max.set)
  head(coords.max.set)
  # node 67
  origin <- "67"
  foo <- dijkstraFrom(max.set, origin)

  # Check output is a gPath
  testthat::expect_true(inherits(foo, "gPath"))

  # Check resulting gPath 'foo' has the same number of rows as coords_max_set
  # (-1 as no path is calculated from origin to origin)
  testthat::expect_equal(length(names(foo)), nrow(coords.max.set) - 1)
})

testthat::test_that("DijkstraFrom works on a gData object", {
  # Create a subset of hgdp data
  hgdp.sub <- hgdp[c(1, 2, 3, 4)]

  # Choose an origin node
  start <- "24988"

  myPath <- dijkstraFrom(hgdp.sub, start)

  # Check output is a gPath
  testthat::expect_true(inherits(myPath, "gPath"))

  # Check that myPath has the expected pairs of nodes
  testthat::expect_equal(names(myPath), c("24988:26898", "24988:11652", "24988:22532", "24988:23709"))
})

testthat::test_that("DijkstraBetween can handle two points on the same node in a gData object", {
  hgdp.sub <- hgdp[getData(hgdp)$Region == "MIDDLE_EAST" |
                     getData(hgdp)$Region == "CENTRAL_SOUTH_ASIA"]
  pop <- getData(hgdp.sub)$Population
  nodes.id <- hgdp.sub@nodes.id

  m <- dijkstraBetween(hgdp.sub)
  d <- geoGraph::gPath2dist(m)

  ## one entry per population
  testthat::expect_equal(attr(d, "Size"), length(pop))

  ## every pair of populations sharing a graph node has distance 0
  d.mat <- as.matrix(d)
  for (i in seq_along(pop)) {
    for (j in seq_along(pop)) {
      if (i != j && nodes.id[i] == nodes.id[j]) {
        testthat::expect_equal(d.mat[i, j], 0)
      }
    }
  }
})

test_that("dijkstraBetween errors when from is empty", {
  expect_error(
    dijkstraBetween(worldgraph.10k, from = character(0), to = "1"),
    "`from` and `to` must be non-empty."
  )
})

test_that("dijkstraBetween errors when to is empty", {
  expect_error(
    dijkstraBetween(worldgraph.10k, from = "1", to = character(0)),
    "`from` and `to` must be non-empty."
  )
})

test_that("dijkstraFrom errors when start node is not in the graph", {
  max.set <- keepMaxConnectedSet(worldgraph.10k)
  # find a node that is in the graph but not in the max_set
  start <- setdiff(getNodes(worldgraph.10k), getNodes(max.set))[1]
  expect_error(
    dijkstraFrom(max.set, start),
    "Starting node is not in x."
  )
})

test_that("dijkstraFrom on a disconnected gGraph computes paths to the connected nodes", {
  x <- worldgraph.10k
  start <- getNodes(keepMaxConnectedSet(x))[1]
  expect_warning(res <- dijkstraFrom(x, start), "Not all nodes are connected")
  reference <- dijkstraFrom(keepMaxConnectedSet(x), start)
  expect_identical(names(res), names(reference))
})

test_that("dijkstraFrom errors when start has no neighbours", {
  disconnected <- dropDeadEdges(rawgraph.10k, thres = 0)
  expect_error(dijkstraFrom(disconnected, "1"), "not connected to any other node")
})

test_that("dijkstraFrom on a disconnected gGraph computes paths to the connected nodes", {
  x <- worldgraph.10k
  start <- getNodes(keepMaxConnectedSet(x))[1]
  expect_warning(res <- dijkstraFrom(x, start), "Not all nodes are connected")
  reference <- dijkstraFrom(keepMaxConnectedSet(x), start)
  expect_identical(names(res), names(reference))
})

test_that("dijkstraBetween works with a single pair of nodes", {
  nodes <- getNodes(rawgraph.10k)[1:2]
  result <- dijkstraBetween(rawgraph.10k, from = nodes[1], to = nodes[2])
  expect_s3_class(result, "gPath")
  expect_equal(length(result), 1L)
})

test_that("dijkstraBetween computes every path from each 'from' to each 'to' node", {
  sq <- makeSquareGrid(n.lon = 5, n.lat = 5, lon.range = c(0, 4), lat.range = c(0, 4))

  one.to.many <- dijkstraBetween(sq, from = "1", to = c("2", "3"))
  expect_equal(names(one.to.many), c("1:2", "1:3"))

  many.to.many <- dijkstraBetween(sq, from = c("1", "2"), to = c("3", "4", "5"))
  expect_equal(
    names(many.to.many),
    c("1:3", "1:4", "1:5", "2:3", "2:4", "2:5")
  )

  # distances agree with single-source computations
  d <- gPath2dist(many.to.many)
  expect_equal(dim(d), c(2L, 3L))
  expect_equal(dimnames(d), list(c("1", "2"), c("3", "4", "5")))
  from1 <- gPath2dist(dijkstraFrom(sq, "1"))
  expect_equal(unname(d["1", ]), unname(from1[c("1:3", "1:4", "1:5")]))
})

test_that("dijkstraBetween with a missing or identical 'to' gives all pairs", {
  sq <- makeSquareGrid(n.lon = 5, n.lat = 5, lon.range = c(0, 4), lat.range = c(0, 4))
  nodes <- c("1", "7", "25")
  p.missing <- dijkstraBetween(sq, from = nodes)
  p.same <- dijkstraBetween(sq, from = nodes, to = nodes)
  expect_identical(p.missing, p.same)
  expect_equal(names(p.same), c("1:7", "1:25", "7:25"))
  expect_s3_class(gPath2dist(p.same), "dist")
})

test_that("dijkstraBetween keeps duplicated nodes in 'from' and 'to'", {
  sq <- makeSquareGrid(n.lon = 5, n.lat = 5, lon.range = c(0, 4), lat.range = c(0, 4))
  p <- dijkstraBetween(sq, from = c("1", "1"), to = c("3", "2"))
  expect_equal(names(p), c("1:3", "1:2", "1:3", "1:2"))
  d <- gPath2dist(p)
  expect_equal(d[1, ], d[2, ])
})

test_that("the xy attribute of a gPath is always a matrix", {
  sq <- makeSquareGrid(n.lon = 5, n.lat = 5, lon.range = c(0, 4), lat.range = c(0, 4))
  p <- dijkstraBetween(sq, from = "1", to = "1")
  expect_true(is.matrix(attr(p, "xy")))
  expect_equal(rownames(attr(p, "xy")), "1")
})

test_that("dijkstraFrom on gData gives informative errors for a bad start", {
  hgdp.sub <- hgdp[1:3]
  habitat <- getNodesAttr(worldgraph.40k, attr.name = "habitat")$habitat
  sea.node <- getNodes(worldgraph.40k)[habitat == "sea"][1]
  expect_error(dijkstraFrom(hgdp.sub, sea.node), "not connected to the locations")
  expect_error(dijkstraFrom(hgdp.sub, "not_a_node"), "Starting node is not in the gGraph")
  expect_error(dijkstraFrom(hgdp.sub, getNodes(hgdp.sub)[1:2]), "single node")

  ## locations in different connected sets: checked before the start
  habitat <- getNodesAttr(worldgraph.40k, attr.name = "habitat")$habitat
  sea.nodes <- getNodes(worldgraph.40k)[habitat == "sea"][1:2]
  apart <- hgdp[1:2]
  apart@nodes.id <- setNames(sea.nodes, names(apart@nodes.id))
  expect_error(dijkstraFrom(apart, "not_a_node"), "Not all locations are connected")
  expect_error(dijkstraFrom(apart, getNodes(hgdp.sub)[1]), "Not all locations are connected")
})

test_that("dijkstraFrom on gGraph requires a single start node", {
  max.set <- keepMaxConnectedSet(worldgraph.10k)
  expect_error(dijkstraFrom(max.set, getNodes(max.set)[1:2]), "single node")
})

test_that("dijkstraBetween(res.type = 'dist') matches gPath2dist(dijkstraBetween())", {
  ## gData (pairwise dist)
  hgdp.sub <- hgdp[c(24, 1, 13, 27, 1), ] # includes co-located duplicate
  expect_identical(
    dijkstraBetween(hgdp.sub, res.type = "dist"),
    gPath2dist(dijkstraBetween(hgdp.sub))
  )

  ## gGraph pairwise (to missing and to == from)
  sq <- makeSquareGrid(n.lon = 5, n.lat = 5, lon.range = c(0, 4), lat.range = c(0, 4))
  nodes <- c("1", "7", "25", "7")
  d.missing <- dijkstraBetween(sq, from = nodes, res.type = "dist")
  d.same <- dijkstraBetween(sq, from = nodes, to = nodes, res.type = "dist")
  expect_identical(d.missing, d.same)
  expect_identical(d.same, gPath2dist(dijkstraBetween(sq, from = nodes)))

  ## gGraph single self-pair (1x1 matrix; double 0 vs gPath2dist's sum(NA, na.rm=TRUE) integer 0L)
  d.one <- dijkstraBetween(sq, from = "1", to = "1", res.type = "dist")
  ref.one <- gPath2dist(dijkstraBetween(sq, from = "1", to = "1"))
  expect_equal(d.one, ref.one, tolerance = 0)
  expect_identical(dimnames(d.one), dimnames(ref.one))
  expect_true(is.double(d.one))

  ## gGraph cross (both |from| < |to| and |from| > |to|, with duplicates)
  expect_identical(
    dijkstraBetween(sq, from = c("1", "1", "2"), to = c("3", "4", "5", "6"), res.type = "dist"),
    gPath2dist(dijkstraBetween(sq, from = c("1", "1", "2"), to = c("3", "4", "5", "6")))
  )
  expect_identical(
    dijkstraBetween(sq, from = c("1", "2", "3", "4", "5"), to = c("20", "25"), res.type = "dist"),
    gPath2dist(dijkstraBetween(sq, from = c("1", "2", "3", "4", "5"), to = c("20", "25")))
  )

  ## floating-point km weights via setDistCosts()
  sq.km <- setDistCosts(sq, miles = FALSE)
  expect_equal(
    dijkstraBetween(sq.km, from = c("1", "7", "13", "25"), res.type = "dist"),
    gPath2dist(dijkstraBetween(sq.km, from = c("1", "7", "13", "25"))),
    tolerance = 1e-12
  )

  ## invalid res.type
  expect_error(dijkstraBetween(sq, from = "1", to = "2", res.type = "bad"), "should be one of")
  expect_error(dijkstraBetween(hgdp.sub, res.type = "bad"), "should be one of")
})

test_that("dijkstraFrom(res.type = 'dist') matches gPath2dist(dijkstraFrom())", {
  ## gData (including start inside gData and duplicates)
  hgdp.sub <- hgdp[c(1, 2, 1, 3, 4)]
  expect_identical(
    dijkstraFrom(hgdp.sub, "24988", res.type = "dist"),
    gPath2dist(dijkstraFrom(hgdp.sub, "24988"))
  )
  start.in <- getNodes(hgdp.sub)[1]
  d.in <- dijkstraFrom(hgdp.sub, start.in, res.type = "dist")
  expect_identical(d.in, gPath2dist(dijkstraFrom(hgdp.sub, start.in)))
  expect_identical(unname(d.in[1]), 0)

  ## gGraph (connected)
  sq <- makeSquareGrid(n.lon = 5, n.lat = 5, lon.range = c(0, 4), lat.range = c(0, 4))
  expect_identical(
    dijkstraFrom(sq, "1", res.type = "dist"),
    gPath2dist(dijkstraFrom(sq, "1"))
  )

  ## gGraph (partially disconnected: emits the same warning and returns matching vector)
  expect_warning(
    d.disc <- dijkstraFrom(worldgraph.10k, "67", res.type = "dist"),
    "Not all nodes are connected to start"
  )
  p.disc <- suppressWarnings(dijkstraFrom(worldgraph.10k, "67"))
  expect_identical(d.disc, gPath2dist(p.disc))

  ## invalid res.type
  expect_error(dijkstraFrom(sq, "1", res.type = "bad"), "should be one of")
  expect_error(dijkstraFrom(hgdp.sub, "24988", res.type = "bad"), "should be one of")
})
