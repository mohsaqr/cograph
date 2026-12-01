#' @title Automatic Node Label Placement
#' @description Chooses, for every node, the side on which its label overlaps
#'   other labels and nodes least.
#' @name splot-label-placement
#' @keywords internal
#' @noRd
NULL

# The eight sides a label can take, as unit directions from the node.
.label_sides <- data.frame(
  position = c("above", "below", "right", "left",
               "above_right", "above_left", "below_right", "below_left"),
  dx = c(0, 0, 1, -1, 1, -1, 1, -1),
  dy = c(1, -1, 0, 0, 1, 1, -1, -1),
  stringsAsFactors = FALSE
)

#' Place node labels
#'
#' Labels whose position is \code{"auto"} are put on one of eight sides of
#' their node (above, below, right, left and the four diagonals), directly
#' outside it. The side is the one with the smallest cost, where the cost is
#' the area the label shares with other labels, with other nodes and with the
#' space outside the plot region, plus a small preference for the side that
#' points away from the center of the layout. Labels are revised one after
#' another, in node order, until a full round changes nothing (at most
#' \code{max_rounds} rounds), following the discrete-position approach to
#' point-feature label placement of Christensen, Marks and Shieber (1995).
#'
#' Labels with a fixed position keep it and count as obstacles for the
#' others: \code{"center"} is on the node and the four plain sides are
#' centered 1.2 radii from it, as \code{splot()} draws them.
#'
#' @param x,y Node centers.
#' @param radius Node radii, in the units of \code{x}.
#' @param width,height Label sizes, in the units of \code{x} and \code{y}. A
#'   node without a label has size 0.
#' @param position Character vector, one per node: \code{"auto"},
#'   \code{"center"}, \code{"above"}, \code{"below"}, \code{"left"} or
#'   \code{"right"}.
#' @param bounds Plot region as \code{c(left, right, bottom, top)}, or NULL
#'   for no limit.
#' @param max_rounds Largest number of revision rounds.
#' @return A data frame with one row per node: \code{x} and \code{y}, the
#'   center of the label, and \code{position}, the side that was chosen.
#' @references
#' Christensen, J., Marks, J., & Shieber, S. (1995). An empirical study of
#' algorithms for point-feature label placement. \emph{ACM Transactions on
#' Graphics}, 14(3), 203-232. \doi{10.1145/212332.212334}
#' @keywords internal
#' @noRd
.place_node_labels <- function(x, y, radius, width, height, position,
                               bounds = NULL, max_rounds = 20L) {
  n <- length(x)
  fixed_sides <- c("center", "above", "below", "left", "right")
  stopifnot(
    "`x`, `y`, `radius`, `width`, `height` and `position` must have one value per node" =
      all(lengths(list(y, radius, width, height, position)) == n),
    "node coordinates and sizes must be finite numbers" =
      is.numeric(c(x, y, radius, width, height)) &&
        all(is.finite(c(x, y, radius, width, height))),
    "`position` must be \"auto\", \"center\", \"above\", \"below\", \"left\" or \"right\"" =
      all(position %in% c("auto", fixed_sides)),
    "`bounds` must be NULL or four finite numbers" =
      is.null(bounds) || (is.numeric(bounds) && length(bounds) == 4L &&
                            all(is.finite(bounds)))
  )
  if (n == 0L) {
    return(data.frame(x = numeric(0), y = numeric(0), position = character(0)))
  }

  # Candidate centers, one column per side. A label directly outside the
  # node: the node edge in that direction, a small gap, then half the label.
  n_sides <- nrow(.label_sides)
  reach <- ifelse(.label_sides$dx != 0 & .label_sides$dy != 0, sqrt(0.5), 1)
  gap <- 0.15 * radius
  side_dx <- matrix(.label_sides$dx, n, n_sides, byrow = TRUE)
  side_dy <- matrix(.label_sides$dy, n, n_sides, byrow = TRUE)
  side_reach <- matrix(reach, n, n_sides, byrow = TRUE)
  cand_x <- x + side_dx * (radius * side_reach + gap + width / 2)
  cand_y <- y + side_dy * (radius * side_reach + gap + height / 2)

  # A fixed label has the same center in every column.
  is_auto <- position == "auto"
  fixed_side <- match(position, .label_sides$position)
  fixed_x <- x + ifelse(is_auto | position == "center", 0,
                        .label_sides$dx[fixed_side] * 1.2 * radius)
  fixed_y <- y + ifelse(is_auto | position == "center", 0,
                        .label_sides$dy[fixed_side] * 1.2 * radius)
  cand_x[!is_auto, ] <- fixed_x[!is_auto]
  cand_y[!is_auto, ] <- fixed_y[!is_auto]

  # Cost that does not depend on the other labels: area shared with other
  # nodes, area outside the plot region, and the preference for the side
  # pointing away from the center of the layout.
  static_cost <- vapply(seq_len(n_sides), function(side) {
    shared <- .box_overlap(cand_x[, side], cand_y[, side], width, height,
                           x, y, 2 * radius, 2 * radius)
    diag(shared) <- 0
    rowSums(shared)
  }, numeric(n))
  dim(static_cost) <- c(n, n_sides)
  if (!is.null(bounds)) {
    inside_w <- pmax(0, pmin(cand_x + width / 2, bounds[2]) -
                       pmax(cand_x - width / 2, bounds[1]))
    inside_h <- pmax(0, pmin(cand_y + height / 2, bounds[4]) -
                       pmax(cand_y - height / 2, bounds[3]))
    static_cost <- static_cost + (width * height - inside_w * inside_h)
  }
  out_x <- x - mean(x)
  out_y <- y - mean(y)
  out_len <- sqrt(out_x^2 + out_y^2)
  side_len <- sqrt(side_dx^2 + side_dy^2)
  toward_outside <- ifelse(out_len > 0,
                           (side_dx * out_x + side_dy * out_y) /
                             (side_len * out_len), 0)
  static_cost <- static_cost + 0.05 * width * height * (1 - toward_outside) / 2

  chosen <- max.col(-static_cost, ties.method = "first")
  chosen[!is_auto] <- 1L
  at <- function(values, side) values[cbind(seq_len(n), side)]

  # A loop is required: the best side of a label depends on where the labels
  # revised before it were put.
  for (round in seq_len(max_rounds)) {
    before <- chosen
    for (node in which(is_auto)) {
      label_x <- at(cand_x, chosen)
      label_y <- at(cand_y, chosen)
      others <- vapply(seq_len(n_sides), function(side) {
        shared <- .box_overlap(cand_x[node, side], cand_y[node, side],
                               width[node], height[node],
                               label_x, label_y, width, height)
        sum(shared[-node])
      }, numeric(1))
      chosen[node] <- which.min(static_cost[node, ] + others)
    }
    if (identical(chosen, before)) break
  }

  data.frame(
    x = at(cand_x, chosen),
    y = at(cand_y, chosen),
    position = ifelse(is_auto, .label_sides$position[chosen], position),
    stringsAsFactors = FALSE
  )
}

#' Area shared by two sets of axis-aligned boxes
#'
#' @param ax,ay,aw,ah Centers, widths and heights of the first set.
#' @param bx,by,bw,bh The same for the second set.
#' @return A matrix with one row per box of the first set and one column per
#'   box of the second set.
#' @keywords internal
#' @noRd
.box_overlap <- function(ax, ay, aw, ah, bx, by, bw, bh) {
  shared_w <- outer(ax + aw / 2, bx + bw / 2, pmin) -
    outer(ax - aw / 2, bx - bw / 2, pmax)
  shared_h <- outer(ay + ah / 2, by + bh / 2, pmin) -
    outer(ay - ah / 2, by - bh / 2, pmax)
  pmax(shared_w, 0) * pmax(shared_h, 0)
}
