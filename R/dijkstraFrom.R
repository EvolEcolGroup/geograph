#' @title Find the minimum cost path
#' @description This function finds the shortest path (or shortest-path
#'    distance) from a given 'source' node to all other nodes connected to it
#'    in the graph using Dijkstra's algorithm. It can be applied to both gGraph
#'    and gData objects.
#' @param x A [`gGraph`] or [`gData`] object.
#' @param start a character string naming the 'source' node.
#' @param res.type Character string specifying what to return: `"gPath"`
#'   (default) returns a [`gPath`] object with full paths and step lengths;
#'   `"dist"` skips path reconstruction and returns a named numeric vector of
#'   distances directly, in the same form as [`gPath2dist()`].
#' @param ... Additional arguments passed to methods (e.g. `res.type`).
#' @return When `res.type = "gPath"`, a [`gPath`] object. When
#'   `res.type = "dist"`, a named numeric vector of shortest-path costs named
#'   `"start:destination"`.
#' @details The function uses the RBGL package to compute the shortest paths. It
#'   checks for the connectivity of the graph and handles cases where there are
#'   duplicated paths.
#' @examples
#' # Using a gData object:
#'
#' # select a few populations from the HGDP dataset
#' hgdp.sub <- hgdp[getData(hgdp)$Population %in%
#'   c("Orcadian", "Adygei", "Russian", "Basque")]
#'
#' # select a location of another HGDP population
#' french.hgdp <- hgdp[getData(hgdp)$Population %in%
#'   c("French")]
#'
#' # Choose an origin node
#' french <- getNodes(french.hgdp)
#'
#' my.path <- dijkstraFrom(hgdp.sub, french)
#' my.dist <- dijkstraFrom(hgdp.sub, french, res.type = "dist")
#'
#' @family dijkstra_methods
#' @export
setGeneric("dijkstraFrom", function(x, start, ...) {
  standardGeneric("dijkstraFrom")
}, signature = c("x"))


#####################
## method for gGraph
#####################
#' @describeIn dijkstraFrom method for gGraph
#' @export
setMethod("dijkstraFrom", "gGraph", function(x, start,
                                             res.type = c("gPath", "dist")) {
  res.type <- match.arg(res.type)
  ## some checks ##
  if (!is.gGraph(x)) stop("x is not a valid gGraph object")
  if (length(start) != 1) stop("start must be a single node.")
  if (!all(start %in% getNodes(x))) stop("Starting node is not in x.")

  ## paths only to the nodes connected to start ##
  myGraph <- getGraph(x)
  connected.sets <- RBGL::connectedComp(myGraph)
  start.set <- connected.sets[[which(vapply(connected.sets, function(e) start %in% e, logical(1)))]]
  if (length(start.set) == 1) stop("Starting node is not connected to any other node.")
  if (length(start.set) < length(getNodes(x))) {
    warning("Not all nodes are connected to start; paths are only computed to the ", length(start.set) - 1, " nodes that are.")
  }

  endNodes <- getNodes(x)[getNodes(x) %in% start.set & getNodes(x) != start]

  if (res.type == "dist") {
    return(.shortestDists(myGraph, start = rep(start, length(endNodes)), finish = endNodes))
  }

  res <- .shortestPaths(myGraph, start = rep(start, length(endNodes)), finish = endNodes)

  ## make it a class "gPath" (output + xy coords) ##
  allNodes <- unique(unlist(lapply(res, function(e) e$path_detail)))
  attr(res, "xy") <- getCoords(x)[allNodes, , drop = FALSE]
  attr(res, "type") <- "from"
  class(res) <- "gPath"

  return(res)
}) # end dijkstraFrom for gGraph


####################
## method for gData
####################
#' @describeIn dijkstraFrom method for gData
#' @export
setMethod("dijkstraFrom", "gData", function(x, start,
                                            res.type = c("gPath", "dist")) {
  res.type <- match.arg(res.type)
  ## some checks ##
  if (!is.gData(x)) stop("x is not a valid gData object")
  if (!exists(x@gGraph.name, envir = .GlobalEnv)) stop(paste("gGraph object", x@gGraph.name, "not found."))
  if (length(x@nodes.id) == 0) stop("No assigned nodes (x@nodes.id is empty).")
  if (length(start) != 1) stop("start must be a single node.")

  ## build the wrapper ##
  myGraph <- get(x@gGraph.name, envir = .GlobalEnv) # myGraph is a gGraph object

  ## connectivity checks (as isConnected(x), then areConnected() with the
  ## start), computing the connected sets only once ##
  if (!is.gGraph(myGraph)) stop(paste(x@gGraph.name, "is not a valid gGraph object."))
  if (!all(getNodes(x) %in% getNodes(myGraph))) stop("Some specified nodes were not found in the gGraph object.")
  connected.sets <- .connectedSets(getGraph(myGraph))
  if (!.inOneSet(connected.sets, unique(getNodes(x)))) stop("Not all locations are connected by the graph")
  if (!start %in% getNodes(myGraph)) stop("Starting node is not in the gGraph object.")
  if (!.inOneSet(connected.sets, unique(c(start, getNodes(x))))) {
    stop("Starting node is not connected to the locations by the graph.")
  }
  coords <- getCoords(myGraph) # store xy for later
  myGraph <- getGraph(myGraph)

  ## wrap: one path (or distance) per location, in the order of the locations ##
  endNodes <- getNodes(x)
  if (res.type == "dist") {
    return(.shortestDists(myGraph, start = rep(start, length(endNodes)), finish = endNodes))
  }

  res <- .shortestPaths(myGraph, start = rep(start, length(endNodes)), finish = endNodes)

  ## make it a class "gPath" (output + xy coords) ##
  allNodes <- unique(unlist(lapply(res, function(e) e$path_detail)))
  attr(res, "xy") <- coords[allNodes, , drop = FALSE]
  attr(res, "type") <- "from"
  class(res) <- "gPath"
  return(res)
}) # end dijkstraFrom for gData
