#' @include classes.R
NULL

#' Resistance distance between nodes of a graph
#'
#' @description This function computes resistance distances between nodes of a
#'   graph. The graph is treated as an electrical circuit with one resistor per
#'   edge, whose resistance is the cost of the edge. The resistance distance
#'   between two nodes is the effective resistance of the circuit between them.
#'   Unlike the least-cost distance ([dijkstraBetween()] and [gPath2dist()]),
#'   which only uses the cheapest route, it uses every route between the two
#'   nodes: each additional route makes them closer. It can be applied to both
#'   gGraph and gData objects.
#' @param x A [`gGraph`] or [`gData`] object.
#' @param from A character vector of node IDs, or a list of such vectors to
#'   compute distances between groups of nodes (e.g. all nodes of a polygon), see
#'   details.
#' @param to A character vector of node IDs. If missing, or identical to
#'   `from`, distances are computed between all pairs of nodes in `from`. Not
#'   used when `from` is a list.
#' @param ... Additional arguments passed to other methods (currently not used).
#' @return
#'   - if `to` is missing or identical to `from` (and has more than one node),
#'     a [`dist`] object of the distances between all pairs of nodes of
#'     `from`, labelled by node ID; this is always the case for the [`gData`]
#'     method, which uses all locations of `x`, labelled by the row names of
#'     their coordinates, in the order of [getData()] (locations on the same
#'     node are at distance 0);
#'   - if `from` is a list, a [`dist`] object of the distances between all pairs
#'     of groups, labelled by the names of the list;
#'   - otherwise, a `length(from) x length(to)` matrix, with node IDs as row
#'     and column names.
#' @details The distances are computed from the graph Laplacian, with one
#'   conductance (1 / cost) per edge. One node is grounded (its row and column
#'   are dropped), the remaining system is factorised once with a sparse
#'   Cholesky decomposition, and solved for the requested nodes only, in blocks.
#'   This keeps the computation fast on large graphs; the memory used grows with
#'   the square of the number of requested nodes, not with the size of the graph.
#'
#'   If `from` is a list, the current enters evenly through all nodes of one
#'   group and leaves evenly through all nodes of the other. The distance is the
#'   average resistance between the nodes of the two groups, minus half of the
#'   average resistance within each group. Groups can overlap, groups with the
#'   same nodes are at distance 0, and groups of one node give the usual
#'   resistance distance. The system is solved once per group and not once per
#'   node, so large groups are not a problem.
#'
#'   Graphs without costs are treated as having a cost of 1 on every edge.
#'   Costs must be positive, finite and the same in both directions of an edge
#'   (resistance distance is not defined for direction-specific costs, see
#'   [setCosts()]). Only the connected set of nodes that contains the requested
#'   nodes is used; all requested nodes must be connected.
#'
#'   On a single chain of edges (e.g. on a tree), the resistance distance equals
#'   the least-cost distance; with alternative routes, it is shorter. On a
#'   two-dimensional grid, it grows with the logarithm of the number of steps
#'   rather than linearly, as genetic differentiation does under isolation by
#'   distance in two dimensions. Values depend on the grid: the same two
#'   locations are further apart on a finer grid, so only compare distances
#'   computed on the same graph.
#'
#'   In population genetics, the resistance distance is the basis of
#'   "isolation by resistance" (McRae 2006), and the distance between
#'   demes fitted by FEEMS (Marcus et al. 2021), whose edge weights are
#'   conductances (1 / cost).
#' @references Klein, D. J. and Randić, M. (1993) Resistance distance. *Journal
#'   of Mathematical Chemistry*, 12, 81--95. \doi{10.1007/BF01164627}
#'
#'   McRae, B. H. (2006) Isolation by resistance. *Evolution*, 60, 1551--1561.
#'   \doi{10.1554/05-321.1}
#'
#'   Marcus, J., Ha, W., Barber, R. F. and Novembre, J. (2021) Fast and flexible
#'   estimation of effective migration surfaces. *eLife*, 10, e61927.
#'   \doi{10.7554/eLife.61927}
#' @seealso [dijkstraBetween()] and [gPath2dist()] for least-cost distances.
#' @examples
#' ## select a few populations from the HGDP dataset
#' hgdp.sub <- hgdp[getData(hgdp)$Population %in%
#'   c("French", "Balochi", "BantuKenya", "Papuan", "Pima")]
#' resistanceBetween(hgdp.sub) # resistance distance
#' gPath2dist(dijkstraBetween(hgdp.sub)) # least-cost distance, for comparison
#'
#' ## between two sets of nodes of a gGraph
#' resistanceBetween(worldgraph.40k, from = c("26898", "11652"), to = "24988")
#'
#' ## between groups of nodes
#' resistanceBetween(worldgraph.40k, from = list(a = c("26898", "11652"), b = "24988"))
#' @export
setGeneric("resistanceBetween", function(x, ...) {
  standardGeneric("resistanceBetween")
})


#####################
## method for gGraph
#####################
#' @export
#' @importFrom Matrix sparseMatrix
#' @describeIn resistanceBetween Method for gGraph
setMethod("resistanceBetween", "gGraph", function(x, from, to) {
  ## some checks ##
  if (!is.gGraph(x)) stop("x is not a valid gGraph object")
  allNodes <- getNodes(x)
  byGroup <- is.list(from)
  if (byGroup) {
    if (!missing(to)) stop("`to` is not used when `from` is a list of groups.")
    if (length(from) < 2 || any(lengths(from) == 0)) {
      stop("`from` must hold at least two groups, each with at least one node.")
    }
    groups <- lapply(from, function(e) unique(as.character(e)))
    from <- to <- unique(unlist(groups, use.names = FALSE))
  } else {
    if (missing(to)) {
      to <- from
    }
    if (length(from) == 0 || length(to) == 0) {
      stop("`from` and `to` must be non-empty.")
    }
    from <- as.character(from)
    to <- as.character(to)
    ## each node is a group of its own
    groups <- as.list(unique(c(from, to)))
    names(groups) <- unlist(groups)
  }
  if (!all(from %in% allNodes)) stop("Some starting nodes are not in x.")
  if (!all(to %in% allNodes)) stop("Some ending nodes are not in x.")
  if (!areConnected(x, unique(c(from, to)))) stop("Not all nodes are connected by the graph.")
  
  ## conductances (1 / cost), one per directed edge ##
  myGraph <- getGraph(x)
  edges <- .edgeTable(myGraph)
  if (length(edges$w) == 0) {
    edges$w <- rep(1, length(edges$from)) # no stored weights: cost 1 per edge
  }
  if (any(!is.finite(edges$w) | edges$w <= 0)) {
    stop("Costs must be positive and finite to compute resistance distances.")
  }
  nNodes <- length(allNodes)
  conductance <- Matrix::sparseMatrix(
    i = edges$from, j = edges$to, x = 1 / edges$w,
    dims = c(nNodes, nNodes)
  )
  if (!Matrix::isSymmetric(conductance)) {
    stop("Resistance distance needs the same cost in both directions of each edge.")
  }
  
  ## keep the connected set holding the nodes (otherwise the system is singular) ##
  sets <- RBGL::connectedComp(myGraph)
  inSet <- match(sets[[which(vapply(sets, function(e) from[1] %in% e, logical(1)))]], allNodes)
  inSet <- sort(inSet)
  conductance <- conductance[inSet, inSet, drop = FALSE]
  laplacian <- Matrix::Diagonal(x = Matrix::rowSums(conductance)) - conductance
  
  ## share of the current that enters each node of the set, one column per group ##
  nSet <- length(inSet)
  nGroups <- length(groups)
  share <- Matrix::sparseMatrix(
    i = match(match(unlist(groups), allNodes), inSet), # positions within the set
    j = rep(seq_len(nGroups), lengths(groups)),
    x = rep(1 / lengths(groups), lengths(groups)),
    dims = c(nSet, nGroups)
  )

  ## ground the last node of the set and solve for the groups ##
  greens <- matrix(0, nGroups, nGroups)
  if (nSet > 1) {
    keep <- seq_len(nSet - 1)
    share <- share[keep, , drop = FALSE] # the grounded node stays at 0
    ## drop = FALSE: with two connected nodes, only one is left once the other is grounded
    cholFactor <- Matrix::Cholesky(Matrix::forceSymmetric(laplacian[keep, keep, drop = FALSE]))
    ## solve in blocks and keep only one value per pair of groups: the full
    ## solution has one row per node of the graph
    blocks <- split(seq_len(nGroups), ceiling(seq_len(nGroups) / 200))
    for (block in blocks) {
      sol <- Matrix::solve(cholFactor, as.matrix(share[, block, drop = FALSE]))
      greens[, block] <- as.matrix(Matrix::crossprod(share, sol))
    }
  }
  res <- outer(diag(greens), diag(greens), "+") - greens - t(greens)
  res[res < 0] <- 0 # rounding errors on (near) zero distances

  ## format the result ##
  dimnames(res) <- list(names(groups), names(groups))
  if (byGroup) {
    res <- stats::as.dist(res)
  } else if (identical(from, to) && length(from) > 1) {
    res <- stats::as.dist(res[from, from, drop = FALSE])
  } else {
    res <- res[from, to, drop = FALSE]
  }
  return(res)
}) # end resistanceBetween for gGraph


#####################
## method for gData
#####################
#' @export
#' @describeIn resistanceBetween Method for gData
setMethod("resistanceBetween", "gData", function(x) {
  ## some checks ##
  if (!is.gData(x)) stop("x is not a valid gData object")
  if (!exists(x@gGraph.name, envir = .GlobalEnv)) stop(paste("gGraph object", x@gGraph.name, "not found."))
  if (length(x@nodes.id) == 0) stop("No assigned nodes (x@nodes.id is empty).")
  
  ## pass the nodes of the locations to the method for gGraph ##
  myGraph <- get(x@gGraph.name, envir = .GlobalEnv)
  myNodes <- getNodes(x)
  if (length(myNodes) < 2) stop("x must have at least two locations.")
  res <- resistanceBetween(myGraph, from = myNodes, to = myNodes)
  attr(res, "Labels") <- rownames(x@coords) # one label per location, as in getData(x)
  return(res)
}) # end resistanceBetween for gData
