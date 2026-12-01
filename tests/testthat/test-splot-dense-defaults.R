# Defaults of splot() for networks of more than 10 nodes.

dense_matrix <- function(n, seed = 2) {
  set.seed(seed)
  m <- matrix(rbinom(n * n, 1, 0.15) * sample(1:5, n * n, replace = TRUE), n)
  m <- pmax(m, t(m))
  diag(m) <- 0
  dimnames(m) <- list(paste("Node", seq_len(n)), paste("Node", seq_len(n)))
  m
}

drawn_network <- function(...) {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  splot(...)
}

test_that("the helper leaves small networks alone and shrinks with size", {
  defaults <- cograph:::.dense_network_defaults
  expect_null(defaults(10, 7))
  expect_null(defaults(3, 7))
  # 40 nodes: (10 / 40)^0.6 = 0.4353 of the default node size and edge width.
  expect_equal(defaults(40, 7),
               list(node_size = 7 * 0.25^0.6, edge_width_factor = 0.25^0.6,
                    label_size = 0.25^0.3, label_position = "fit"))
  expect_equal(defaults(40, 7)$node_size, 3.047, tolerance = 1e-3)
  # No jump where the rule starts.
  expect_equal(defaults(11, 7)$node_size, 7, tolerance = 0.06)
  # Floors: node size one seventh of the default, label size 0.5.
  expect_equal(defaults(1000, 7)$node_size, 1)
  expect_equal(defaults(1000, 7)$label_size, 0.5)
  sizes <- vapply(11:300, \(n) defaults(n, 7)$node_size, numeric(1))
  expect_true(all(diff(sizes) <= 0))
  expect_error(defaults(-1, 7))
  expect_error(defaults(30, 0))
})

test_that("a network of 10 nodes is drawn with the usual defaults", {
  nodes <- get_nodes(drawn_network(dense_matrix(10), layout = "circle"))
  expect_equal(unique(nodes$node_size), 7 * 0.015)
  edges <- get_edges(drawn_network(dense_matrix(10), layout = "circle"))
  expect_gt(max(edges$edge_size), 2)
})

test_that("a larger network gets smaller nodes, thinner edges and outside labels", {
  placed <- list()
  local_mocked_bindings(
    draw_node_label_base = function(x, y, label, cex, ...) {
      placed[[length(placed) + 1L]] <<- data.frame(x = x, y = y, cex = cex)
      invisible(NULL)
    },
    .package = "cograph"
  )
  plotted <- drawn_network(dense_matrix(40), layout = "circle")
  labels_drawn <- do.call(rbind, placed)
  nodes <- get_nodes(plotted)
  edges <- get_edges(plotted)
  expect_equal(unique(nodes$node_size), 7 * 0.25^0.6 * 0.015)
  expect_equal(unique(labels_drawn$cex), 0.25^0.3)
  from_node <- sqrt((labels_drawn$x - nodes$plot_x)^2 +
                      (labels_drawn$y - nodes$plot_y)^2)
  expect_true(all(from_node > nodes$node_size))

  wide <- get_edges(drawn_network(dense_matrix(40), layout = "circle",
                                  edge_width_range = c(0.1, 4)))
  expect_equal(max(edges$edge_size), max(wide$edge_size) * 0.25^0.6)
})

test_that("labels that fit stay on the nodes", {
  placed <- list()
  local_mocked_bindings(
    draw_node_label_base = function(x, y, label, cex, ...) {
      placed[[length(placed) + 1L]] <<- data.frame(x = x, y = y, cex = cex)
      invisible(NULL)
    },
    .package = "cograph"
  )
  short <- dense_matrix(20)
  dimnames(short) <- list(LETTERS[1:20], LETTERS[1:20])
  plotted <- drawn_network(short, layout = "circle")
  labels_drawn <- do.call(rbind, placed)
  nodes <- get_nodes(plotted)
  expect_equal(labels_drawn$x, nodes$plot_x)
  expect_equal(labels_drawn$y, nodes$plot_y)

  placed <- list()
  outside <- drawn_network(short, layout = "circle", label_position = "auto")
  labels_drawn <- do.call(rbind, placed)
  expect_true(all(abs(labels_drawn$x - get_nodes(outside)$plot_x) +
                    abs(labels_drawn$y - get_nodes(outside)$plot_y) > 0))
})

test_that("arguments given by the caller are kept", {
  placed <- list()
  local_mocked_bindings(
    draw_node_label_base = function(x, y, label, cex, ...) {
      placed[[length(placed) + 1L]] <<- data.frame(x = x, y = y, cex = cex)
      invisible(NULL)
    },
    .package = "cograph"
  )
  plotted <- drawn_network(dense_matrix(40), layout = "circle", node_size = 6)
  nodes <- get_nodes(plotted)
  placed <- do.call(rbind, placed)
  expect_equal(unique(nodes$node_size), 6 * 0.015)
  # With the node size given, labels stay centered on the nodes.
  expect_equal(placed$x, nodes$plot_x)
  expect_equal(placed$y, nodes$plot_y)

  placed <- list()
  centered <- drawn_network(dense_matrix(40), layout = "circle",
                            label_position = "center", label_size = 0.9)
  placed <- do.call(rbind, placed)
  expect_equal(placed$x, get_nodes(centered)$plot_x)
  expect_equal(unique(placed$cex), 0.9)
})
