#' @title Gephi Fruchterman-Reingold Layout
#' @description Force-directed layout that reproduces the Fruchterman-Reingold
#'   layout of Gephi.
#' @name layout-gephi-fr
#' @keywords internal
#' @noRd
NULL

#' Gephi Fruchterman-Reingold Layout
#'
#' Computes node positions with the Fruchterman-Reingold layout as it is
#' implemented in Gephi (class
#' \code{org.gephi.layout.plugin.fruchterman.FruchtermanReingold}). Every pass
#' applies the same forces, constants and displacement limit as one pass of
#' Gephi's \code{goAlgo()}, so the same starting positions and the same number
#' of passes give Gephi's coordinates.
#'
#' @details
#' One pass moves every node once. With \eqn{n} nodes, the ideal distance is
#' \eqn{k = \sqrt{10000 \cdot area / (1 + n)}}{k = sqrt(10000 * area / (1 + n))}.
#' \itemize{
#'   \item Repulsion: every pair of nodes at distance \eqn{d} is pushed apart
#'     with force \eqn{k^2 / d}.
#'   \item Attraction: the two ends of every edge are pulled together with
#'     force \eqn{d^2 / k}. Edge weights are not used. Every edge counts once,
#'     so a pair of nodes joined in both directions is pulled twice. Self-loops
#'     have no effect.
#'   \item Gravity: every node is pulled toward the origin with force
#'     \eqn{0.01 \, k \cdot gravity \cdot d}{0.01 * k * gravity * d}, where
#'     \eqn{d} is its distance from the origin. Gravity is what keeps the
#'     components of a disconnected network close to one another.
#'   \item The summed force is multiplied by \eqn{speed / 800} and the node
#'     moves by that amount, but never further than
#'     \eqn{\sqrt{10000 \cdot area} / 10 \cdot speed / 800}{sqrt(10000 * area) / 10 * speed / 800}
#'     in one pass (1.25 units with the default settings).
#' }
#' As in Gephi, a node that lies exactly on the origin does not move, and two
#' nodes at exactly the same position do not repel each other.
#'
#' Gephi runs the passes until the user stops the layout. Here the passes run
#' until no node moves more than \code{tolerance} in one pass, which is the
#' state a Gephi user sees when the layout has come to rest. Set
#' \code{iterations} to run a fixed number of passes instead.
#'
#' Gephi stores coordinates as 32-bit numbers and R as 64-bit numbers, so
#' coordinates agree with Gephi to about six significant digits after a few
#' passes; the difference grows slowly with the number of passes.
#'
#' The layout needs no other package. Each pass handles all pairs of nodes, so
#' the time per pass grows with the square of the number of nodes, and a
#' layout usually needs between 10000 and 50000 passes to come to rest: about
#' one second for 50 nodes, a few seconds for 100 and a minute or more for
#' 400. For a large network, set \code{iterations} to accept an earlier state,
#' as a Gephi user does by stopping the layout.
#'
#' @param network A \code{CographNetwork} or \code{cograph_network} object.
#' @param area Area parameter of Gephi (default: 10000). A larger area spreads
#'   the nodes further apart.
#' @param gravity Strength of the pull toward the origin (default: 10, as in
#'   Gephi).
#' @param speed Speed parameter of Gephi (default: 1). Larger values take
#'   larger steps. Values well above 1 make the nodes oscillate instead of
#'   coming to rest.
#' @param iterations Number of passes to run. NULL (default) runs until the
#'   layout has come to rest (see \code{tolerance}) or \code{max_iterations}
#'   is reached.
#' @param tolerance Largest distance, in layout units, that any node may move
#'   in one pass for the layout to count as at rest (default: 0.001). Used
#'   only when \code{iterations} is NULL.
#' @param max_iterations Upper limit on the number of passes when
#'   \code{iterations} is NULL (default: 50000).
#' @param seed Random seed for the random starting positions. NULL (default)
#'   uses the current random state. When a seed is given, the caller's random
#'   state is restored on exit.
#' @param initial Optional starting positions in layout units, a matrix with
#'   two columns or a data frame with columns \code{x} and \code{y}, one row
#'   per node. NULL (default) draws each coordinate uniformly from
#'   \eqn{[-490, 510]}, the range Gephi uses when it gives nodes a random
#'   position.
#' @param ... Additional arguments. \code{niter}, the earlier name of
#'   \code{iterations}, is still accepted; anything else is ignored.
#' @return A data frame with columns \code{x} and \code{y} and one row per
#'   node, in Gephi's layout units (not rescaled). The attribute
#'   \code{iterations} holds the number of passes that were run and the
#'   attribute \code{converged} is TRUE when the last pass moved no node more
#'   than \code{tolerance}.
#'
#'   A warning of class \code{cograph_layout_not_converged} is raised when
#'   \code{iterations} is NULL and the layout has not come to rest after
#'   \code{max_iterations} passes. Invalid arguments raise an error of class
#'   \code{cograph_bad_layout_input}.
#'
#' @references
#' Fruchterman, T. M. J., & Reingold, E. M. (1991). Graph drawing by
#' force-directed placement. \emph{Software: Practice and Experience}, 21(11),
#' 1129-1164. \doi{10.1002/spe.4380211102}
#'
#' Bastian, M., Heymann, S., & Jacomy, M. (2009). Gephi: An open source
#' software for exploring and manipulating networks. \emph{Proceedings of the
#' International AAAI Conference on Web and Social Media}, 3(1), 361-362.
#' \doi{10.1609/icwsm.v3i1.13937}
#'
#' @seealso \code{\link{layout_spring}}
#'
#' @examples
#' layout_gephi_fr(CographNetwork$new(regulation_net), seed = 42)
#'
#' @export
layout_gephi_fr <- function(network, area = 10000, gravity = 10, speed = 1,
                            iterations = NULL, tolerance = 0.001,
                            max_iterations = 50000, seed = NULL,
                            initial = NULL, ...) {
  iterations <- iterations %||% list(...)$niter
  is_number <- function(v) is.numeric(v) && length(v) == 1L && is.finite(v)
  is_count <- function(v) is_number(v) && v >= 0 && isTRUE(all.equal(v, round(v)))
  .gephi_fr_check(is_number(area) && area > 0,
                  "`area` must be a single positive number")
  .gephi_fr_check(is_number(gravity) && gravity >= 0,
                  "`gravity` must be a single non-negative number")
  .gephi_fr_check(is_number(speed) && speed > 0,
                  "`speed` must be a single positive number")
  .gephi_fr_check(is.null(iterations) || is_count(iterations),
                  "`iterations` must be NULL or a single non-negative whole number")
  .gephi_fr_check(is_number(tolerance) && tolerance >= 0,
                  "`tolerance` must be a single non-negative number")
  .gephi_fr_check(is_count(max_iterations),
                  "`max_iterations` must be a single non-negative whole number")

  is_s3_network <- inherits(network, "cograph_network")
  n <- if (is_s3_network) n_nodes(network) else network$n_nodes
  if (n == 0) {
    return(.gephi_fr_result(matrix(numeric(0), ncol = 2), 0L, TRUE))
  }

  if (!is.null(seed)) {
    saved_rng <- .save_rng()
    on.exit(.restore_rng(saved_rng), add = TRUE)
    set.seed(seed)
  }

  pos <- if (is.null(initial)) {
    # Gephi's AbstractLayout.setRandomPosition():
    # (float) ((0.01 + random.nextDouble()) * 1000) - 500 on each axis.
    matrix((0.01 + stats::runif(2 * n)) * 1000 - 500, ncol = 2)
  } else {
    .gephi_fr_initial(initial, n)
  }

  edges <- if (is_s3_network) get_edges(network) else network$get_edges()
  has_edges <- !is.null(edges) && nrow(edges) > 0
  from <- if (has_edges) as.integer(edges$from) else integer(0)
  to <- if (has_edges) as.integer(edges$to) else integer(0)

  # float k = (float) Math.sqrt((AREA_MULTIPLICATOR * area) / (1f + nodes.length));
  # float maxDisplace = (float) (Math.sqrt(AREA_MULTIPLICATOR * area) / 10f);
  k <- sqrt(.gephi_fr_area_multiplicator * area / (1 + n))
  max_displace <- sqrt(.gephi_fr_area_multiplicator * area) / 10

  until_rest <- is.null(iterations)
  n_passes <- if (until_rest) max_iterations else iterations
  passes_run <- 0L
  largest_move <- Inf
  # A loop is required: every pass starts from the positions the previous
  # pass produced.
  for (pass in seq_len(n_passes)) {
    moved <- .gephi_fr_pass(pos, from, to, k, max_displace, gravity, speed)
    pos <- moved$pos
    largest_move <- moved$largest_move
    passes_run <- pass
    if (until_rest && largest_move <= tolerance) break
  }

  converged <- largest_move <= tolerance
  if (until_rest && !converged) {
    warning(warningCondition(
      sprintf(paste0(
        "The Gephi layout was still moving after %d passes (largest move in ",
        "the last pass: %.3g units, tolerance: %.3g). Raise `max_iterations` ",
        "or `tolerance`, or lower `speed`."
      ), passes_run, largest_move, tolerance),
      class = "cograph_layout_not_converged", call = NULL
    ))
  }

  .gephi_fr_result(pos, passes_run, converged)
}

# Constants of Gephi's FruchtermanReingold class.
.gephi_fr_speed_divisor <- 800
.gephi_fr_area_multiplicator <- 10000

#' One pass of Gephi's Fruchterman-Reingold layout
#'
#' The body of \code{goAlgo()}, with the loops over pairs and edges written as
#' matrix operations.
#'
#' @param pos Numeric matrix, one row per node, columns x and y.
#' @param from,to Integer node indices of the edge ends.
#' @param k Ideal distance.
#' @param max_displace Displacement limit before the speed factor.
#' @param gravity,speed Gephi's gravity and speed.
#' @return A list with the new positions \code{pos} and \code{largest_move},
#'   the largest distance a node moved in this pass.
#' @keywords internal
#' @noRd
.gephi_fr_pass <- function(pos, from, to, k, max_displace, gravity, speed) {
  n <- nrow(pos)

  # Repulsion. Java: repulsiveF = k * k / dist; dx += xDist / dist * repulsiveF,
  # that is xDist * k^2 / dist^2, summed over the other nodes with dist > 0.
  # With push[i, j] = k^2 / dist^2 the sum over j of (x_i - x_j) * push[i, j]
  # is x_i * rowSums(push) - push %*% x, which needs one n x n matrix.
  x <- pos[, 1]
  y <- pos[, 2]
  sq_dist <- (x - rep(x, each = n))^2 + (y - rep(y, each = n))^2
  dim(sq_dist) <- c(n, n)
  push <- k^2 / sq_dist
  push[seq.int(1L, n * n, by = n + 1L)] <- 0
  push_total <- rowSums(push)
  if (!all(is.finite(push_total))) {
    # Two nodes share a position: Java skips such a pair (dist > 0 fails).
    push[sq_dist == 0] <- 0
    push_total <- rowSums(push)
  }
  disp <- pos * push_total - push %*% pos

  # Attraction. Java: attractiveF = dist * dist / k; the source gets
  # -xDist / dist * attractiveF and the target the opposite, for dist > 0.
  # At dist == 0 the term below is zero, so no guard is needed.
  if (length(from) > 0) {
    edge_x <- pos[from, 1] - pos[to, 1]
    edge_y <- pos[from, 2] - pos[to, 2]
    pull <- sqrt(edge_x^2 + edge_y^2) / k
    pulled <- rowsum(
      cbind(c(-edge_x, edge_x) * pull, c(-edge_y, edge_y) * pull),
      c(from, to), reorder = FALSE
    )
    rows <- as.integer(rownames(pulled))
    disp[rows, ] <- disp[rows, ] + pulled
  }

  # Gravity. Java: gf = 0.01 * k * gravity * d; dx -= gf * x / d.
  disp <- disp - 0.01 * k * gravity * pos

  # Speed, then the limited move. Java: limitedDist = min(maxDisplace *
  # (speed / SPEED_DIVISOR), dist); x += xDist / dist * limitedDist.
  speed_ratio <- speed / .gephi_fr_speed_divisor
  disp <- disp * speed_ratio
  disp_len <- sqrt(rowSums(disp^2))
  move_len <- pmin(max_displace * speed_ratio, disp_len)
  # Java computes gf * x / d with d == 0 for a node on the origin, which is
  # NaN, and a node with a NaN displacement is not moved. A displacement that
  # overflowed is not moved either (!Float.isInfinite(dist)).
  movable <- disp_len > 0 & is.finite(disp_len) &
    !(pos[, 1] == 0 & pos[, 2] == 0)
  move_len[!movable] <- 0
  step_scale <- move_len / disp_len
  step_scale[!movable] <- 0

  list(pos = pos + disp * step_scale, largest_move = max(move_len))
}

#' Validate and coerce starting positions
#' @keywords internal
#' @noRd
.gephi_fr_initial <- function(initial, n) {
  pos <- if (is.data.frame(initial)) {
    .gephi_fr_check(all(c("x", "y") %in% names(initial)),
                    "`initial` must have columns `x` and `y`")
    cbind(initial$x, initial$y)
  } else {
    .gephi_fr_check(is.matrix(initial) && ncol(initial) == 2L,
                    "`initial` must be a two-column matrix or a data frame")
    unname(initial)
  }
  .gephi_fr_check(
    is.numeric(pos) && nrow(pos) == n && all(is.finite(pos)),
    sprintf("`initial` must hold %d rows of finite numbers, one per node", n)
  )
  storage.mode(pos) <- "double"
  pos
}

#' Stop with a classed error unless a condition holds
#' @keywords internal
#' @noRd
.gephi_fr_check <- function(ok, message) {
  if (!isTRUE(ok)) {
    stop(errorCondition(message, class = "cograph_bad_layout_input",
                        call = NULL))
  }
  invisible(TRUE)
}

#' Build the returned data frame
#' @keywords internal
#' @noRd
.gephi_fr_result <- function(pos, iterations, converged) {
  result <- data.frame(x = pos[, 1], y = pos[, 2])
  attr(result, "iterations") <- as.integer(iterations)
  attr(result, "converged") <- converged
  result
}
