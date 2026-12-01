#' @title Component Helpers for Layouts
#' @description Connected components of an edge list and packing of
#'   separately computed component layouts.
#' @name layout-components
#' @keywords internal
#' @noRd
NULL

#' Connected components of an edge list
#'
#' Edge direction is ignored. Every node starts with its own label and takes
#' the smallest label among itself and its neighbours until nothing changes.
#'
#' @param n Number of nodes.
#' @param from,to Integer node indices of the edge ends.
#' @return An integer vector of length \code{n} with the component number of
#'   every node. Components are numbered in order of their first node.
#' @keywords internal
#' @noRd
.connected_components <- function(n, from, to) {
  stopifnot(
    "`n` must be a single non-negative whole number" =
      is.numeric(n) && length(n) == 1L && n >= 0,
    "`from` and `to` must have the same length" = length(from) == length(to)
  )
  label <- seq_len(n)
  ends <- c(from, to)
  # A loop is required: labels spread one step further in every round, and a
  # round starts from the labels the previous round produced.
  repeat {
    smallest <- pmin(label[from], label[to])
    # Assign in decreasing order, so the smallest candidate is written last.
    by_size <- order(c(smallest, smallest), decreasing = TRUE)
    updated <- label
    updated[ends[by_size]] <- c(smallest, smallest)[by_size]
    updated <- updated[updated]
    if (identical(updated, label)) break
    label <- updated
  }
  match(label, unique(label))
}

#' Pack separately computed layouts side by side
#'
#' Places the bounding boxes of the layouts on rows, largest first, and
#' starts a new row when the next box would make the row wider than the
#' target width. The target width is the side of a square with the total
#' area of the boxes, or the widest box if that is larger. Every row is
#' centered, and rows run from top to bottom.
#'
#' @param layouts List of two-column numeric matrices, one per component.
#' @param gap Free space kept between neighbouring bounding boxes.
#' @return The list of matrices, each shifted to its packed place. Order and
#'   shapes are unchanged.
#' @keywords internal
#' @noRd
.pack_layouts <- function(layouts, gap) {
  stopifnot(
    "`layouts` must be a list of two-column matrices" =
      is.list(layouts) &&
        all(vapply(layouts, \(m) is.matrix(m) && ncol(m) == 2L, logical(1))),
    "`gap` must be a single non-negative number" =
      is.numeric(gap) && length(gap) == 1L && is.finite(gap) && gap >= 0
  )
  if (length(layouts) == 0L) return(layouts)

  lower <- vapply(layouts, \(m) c(min(m[, 1]), min(m[, 2])), numeric(2))
  upper <- vapply(layouts, \(m) c(max(m[, 1]), max(m[, 2])), numeric(2))
  width <- upper[1, ] - lower[1, ] + gap
  height <- upper[2, ] - lower[2, ] + gap

  # Largest box first; the index breaks ties so the result is deterministic.
  by_area <- order(-(width * height), seq_along(layouts))
  box_width <- width[by_area]
  box_height <- height[by_area]
  row_width <- max(box_width, sqrt(sum(box_width * box_height)))

  # Row of every box. A loop is required: whether a box starts a new row
  # depends on how full the previous boxes left the current row.
  row <- integer(length(by_area))
  left <- numeric(length(by_area))
  current_row <- 1L
  filled <- 0
  for (i in seq_along(by_area)) {
    if (filled > 0 && filled + box_width[i] > row_width * (1 + 1e-9)) {
      current_row <- current_row + 1L
      filled <- 0
    }
    row[i] <- current_row
    left[i] <- filled
    filled <- filled + box_width[i]
  }

  row_height <- as.vector(tapply(box_height, row, max))
  row_total_width <- as.vector(tapply(box_width, row, sum))
  row_top <- cumsum(c(0, row_height[-length(row_height)]))
  center_x <- numeric(length(layouts))
  center_y <- numeric(length(layouts))
  center_x[by_area] <- left + box_width / 2 - row_total_width[row] / 2
  center_y[by_area] <- -(row_top[row] + row_height[row] / 2)

  Map(function(m, lo_x, hi_x, lo_y, hi_y, cx, cy) {
    cbind(m[, 1] - (lo_x + hi_x) / 2 + cx, m[, 2] - (lo_y + hi_y) / 2 + cy)
  }, layouts, lower[1, ], upper[1, ], lower[2, ], upper[2, ], center_x, center_y)
}
