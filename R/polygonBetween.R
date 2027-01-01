#' @title Least-cost paths between two polygons
#'
#' @description This function computes least-cost path distances between all nodes
#' belonging to two polygons in a [`gGraph`] using `dijkstraBetween.`
#' The polygons are specified via a node attribute layer. Optionally, only outline
#' nodes (nodes with at least one neighbor outside the polygon) are used to
#' reduce computation time.
#'
#' @param g [`gGraph`] object with edge costs already defined.
#' @param layer Character. Name of the node attribute layer containing polygon
#'   membership.
#' @param from Character. Name of the first polygon.
#' @param to Character. Name of the second polygon.
#' @param outline Logical. If `TRUE`, only outline nodes of each polygon
#'   (nodes with at least one neighbor outside the polygon) are used. Defaults
#'   to `TRUE`.
#' @param res.type Character string specifying what to return: `"gPath"`
#'   (default) returns a [`gPath`] object with full paths; `"dist"` skips path
#'   reconstruction and returns the `from` x `to` matrix of shortest-path costs
#'   directly (same as calling [`gPath2dist()`] on the `"gPath"` result).
#'
#' @return When `res.type = "gPath"`, a [`gPath`] object with the least-cost
#'   paths from each node of the first polygon to each node of the second (see
#'   [`dijkstraBetween`]); use [`gPath2dist`] to obtain the matrix of their
#'   costs. When `res.type = "dist"`, that matrix is returned directly. Returns
#'   `NA` if `outline = TRUE` and one of the polygons has no outline node.
#'
#' @details
#' The function extracts all nodes belonging to the two specified polygons and
#' computes least-cost paths between them using `dijkstraBetween.`
#' If `outline = TRUE`, the computation is restricted to outline nodes of
#' each polygon, which can substantially reduce runtime for large polygons.
#'
#' @examples
#' world.countries <- rnaturalearth::ne_countries(
#'   scale = "medium",
#'   returnclass = "sf"
#' )
#' newGraph <- assignByPolygon(rawgraph.10k,
#'   layer = world.countries,
#'   attr = c("continent", "name")
#' )
#' test <- polygonBetween(newGraph, layer = "name", "Spain", "Germany", outline = TRUE)
#' plot(newGraph, col = NA, reset = TRUE)
#' plot(test, col = "red")
#'
#' @export


polygonBetween <- function(g, layer, from, to, outline = TRUE,
                           res.type = c("gPath", "dist")) {
  res.type <- match.arg(res.type)
  if (!inherits(g, "gGraph")) {
    stop("g must be a gGraph object; for a gData, use dijkstraBetween() on its gGraph.")
  }
  
  if (!layer %in% colnames(getNodesAttr(g))) {
    stop(sprintf("Layer '%s' not found in node attributes.", layer))
  }
  
  # get node attributes
  node.attr <- getNodesAttr(g)[[layer]]
  node.ids <- getNodes(g)
  
  # extract nodes belonging to each polygon
  nodes.from <- node.ids[node.attr %in% from]
  nodes.to <- node.ids[node.attr %in% to]
  
  if (length(nodes.from) == 0 || length(nodes.to) == 0) {
    stop("One or both polygons contain no nodes.")
  }
  
  # edge table, on node positions
  et <- .edgeTable(getGraph(g), weights = FALSE)
  
  # function to compute outline nodes: nodes of the polygon with a neighbour
  # outside it (nodes without neighbours are not outline nodes), in the order
  # of nodes.polygon
  polygonOutlineNodes <- function(nodes.polygon) {
    idx <- match(nodes.polygon, node.ids)
    in.polygon <- logical(length(node.ids))
    in.polygon[idx] <- TRUE
    is.outline <- logical(length(node.ids))
    is.outline[et$from[in.polygon[et$from] & !in.polygon[et$to]]] <- TRUE
    nodes.polygon[is.outline[idx]]
  }
  
  # optionally restrict to outline nodes
  if (outline) {
    nodes.from <- polygonOutlineNodes(nodes.from)
    nodes.to <- polygonOutlineNodes(nodes.to)
    
    if (length(nodes.from) == 0 || length(nodes.to) == 0) {
      return(NA)
    }
  }
  
  # compute least-cost paths or distances
  dijkstraBetween(g, from = nodes.from, to = nodes.to, res.type = res.type)
}