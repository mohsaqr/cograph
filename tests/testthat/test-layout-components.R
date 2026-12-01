# Disconnected networks in the spring layout, component packing and the
# order of groups in the legend.

test_that("connected components are found and numbered by first node", {
  expect_identical(
    cograph:::.connected_components(7, c(1, 2, 5, 7), c(2, 3, 6, 7)),
    c(1L, 1L, 1L, 2L, 3L, 3L, 4L)
  )
  expect_identical(cograph:::.connected_components(3, integer(0), integer(0)), 1:3)
  # A long path needs many rounds of label spreading.
  expect_identical(cograph:::.connected_components(200, 200:2, 199:1), rep(1L, 200))

  skip_if_not_installed("igraph")
  set.seed(4)
  from <- sample(60, 45, replace = TRUE)
  to <- sample(60, 45, replace = TRUE)
  graph <- igraph::make_empty_graph(60, directed = FALSE) |>
    igraph::add_edges(as.vector(rbind(from, to)))
  ours <- cograph:::.connected_components(60, from, to)
  theirs <- igraph::components(graph)$membership
  expect_identical(ours, match(theirs, unique(theirs)))
})

test_that("packed layouts keep their shape and do not overlap", {
  set.seed(8)
  layouts <- lapply(c(30, 1, 5, 2, 1, 9), \(size) matrix(rnorm(2 * size, sd = sqrt(size)), ncol = 2))
  packed <- cograph:::.pack_layouts(layouts, gap = 1)
  expect_equal(lapply(packed, dist), lapply(layouts, dist))

  box <- vapply(packed, \(m) c(min(m[, 1]), max(m[, 1]), min(m[, 2]), max(m[, 2])), numeric(4))
  pairs <- utils::combn(length(packed), 2)
  apart_x <- pmax(box[1, pairs[1, ]] - box[2, pairs[2, ]], box[1, pairs[2, ]] - box[2, pairs[1, ]])
  apart_y <- pmax(box[3, pairs[1, ]] - box[4, pairs[2, ]], box[3, pairs[2, ]] - box[4, pairs[1, ]])
  # Every pair of bounding boxes is at least the gap apart on one axis.
  expect_true(all(pmax(apart_x, apart_y) >= 1 - 1e-9))

  expect_error(cograph:::.pack_layouts(list(1:3), gap = 1))
  expect_identical(cograph:::.pack_layouts(list(), gap = 1), list())
})

test_that("spring keeps a small component next to the large one", {
  set.seed(21)
  adjacency <- matrix(0, 33, 33)
  adjacency[1:30, 1:30] <- rbinom(900, 1, 0.2)
  adjacency[31, 32] <- 1
  adjacency[32, 33] <- 1
  adjacency <- pmax(adjacency, t(adjacency))
  diag(adjacency) <- 0
  expect_identical(max(cograph:::.connected_components(
    33, row(adjacency)[adjacency > 0], col(adjacency)[adjacency > 0]
  )), 2L)

  result <- layout_spring(as_cograph(adjacency), seed = 2)
  expect_identical(dim(result), c(33L, 2L))
  expect_true(all(result$x >= 0.05 - 1e-12 & result$x <= 0.95 + 1e-12))
  expect_true(all(result$y >= 0.05 - 1e-12 & result$y <= 0.95 + 1e-12))

  # The bounding boxes of the two components do not intersect, and the gap
  # between them is smaller than the large component is wide.
  large <- result[1:30, ]
  small <- result[31:33, ]
  gap_x <- max(min(small$x) - max(large$x), min(large$x) - max(small$x))
  gap_y <- max(min(small$y) - max(large$y), min(large$y) - max(small$y))
  gap <- max(gap_x, gap_y)
  expect_gt(gap, 0)
  expect_lt(gap, diff(range(large$x)) / 2)
  # The large component fills most of the drawing area.
  expect_gt(max(diff(range(large$x)), diff(range(large$y))), 0.6)

  expect_identical(result, layout_spring(as_cograph(adjacency), seed = 2))
})

test_that("spring places isolated nodes without overlap", {
  adjacency <- matrix(0, 9, 9)
  adjacency[1, 2] <- adjacency[2, 3] <- adjacency[3, 1] <- 1
  adjacency <- pmax(adjacency, t(adjacency))
  result <- layout_spring(as_cograph(adjacency), seed = 1)
  expect_true(all(is.finite(c(result$x, result$y))))
  expect_gt(min(dist(result)), 0.01)
})

test_that("legend groups are shown in level or sorted order", {
  order_of <- cograph:::.group_display_order
  expect_identical(
    order_of(c("Community 2", "Community 10", "Community 1", "Community 3")),
    c("Community 1", "Community 2", "Community 3", "Community 10")
  )
  expect_identical(order_of(factor(c("lo", "hi", "mid"), levels = c("lo", "mid", "hi", "none"))),
                   c("lo", "mid", "hi"))
  expect_identical(order_of(c(3, 1, 2, 1)), c("1", "2", "3"))
  expect_identical(order_of(c("b", "a", NA, "b")), c("a", "b"))

  drawn <- NULL
  local_mocked_bindings(
    .render_legend_base = function(legend, ...) {
      drawn <<- legend
      invisible(NULL)
    },
    .package = "cograph"
  )
  adjacency <- matrix(1, 4, 4)
  diag(adjacency) <- 0
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  splot(adjacency, groups = c("Community 2", "Community 3", "Community 1", "Community 2"),
        legend = TRUE, legend_edge_colors = FALSE)
  expect_identical(drawn, c("Community 1", "Community 2", "Community 3"))
})
