# Automatic node label placement (label_position = "auto").

label_overlap <- function(placed, width, height) {
  shared <- cograph:::.box_overlap(placed$x, placed$y, width, height,
                                   placed$x, placed$y, width, height)
  sum(shared[upper.tri(shared)])
}

crowded_nodes <- function(n = 40, seed = 5) {
  set.seed(seed)
  list(x = runif(n), y = runif(n), radius = rep(0.015, n),
       width = runif(n, 0.08, 0.14), height = rep(0.025, n))
}

test_that("box overlap is the shared area", {
  # Unit squares centered 0.5 apart on x share half their area; squares that
  # only touch, or are apart, share none.
  shared <- cograph:::.box_overlap(0, 0, 1, 1, c(0.5, 1, 3, 0.5), c(0, 0, 0, 0.5), 1, 1)
  expect_equal(as.vector(shared), c(0.5, 0, 0, 0.25))
})

test_that("two neighbours get labels that do not collide", {
  # Side by side and closer than a label is wide: "below" for both collides.
  below <- cograph:::.place_node_labels(
    x = c(0, 0.1), y = c(0, 0), radius = c(0.02, 0.02),
    width = c(0.3, 0.3), height = c(0.05, 0.05), position = c("below", "below")
  )
  expect_gt(label_overlap(below, c(0.3, 0.3), c(0.05, 0.05)), 0)
  auto <- cograph:::.place_node_labels(
    x = c(0, 0.1), y = c(0, 0), radius = c(0.02, 0.02),
    width = c(0.3, 0.3), height = c(0.05, 0.05), position = c("auto", "auto")
  )
  expect_identical(label_overlap(auto, c(0.3, 0.3), c(0.05, 0.05)), 0)
  expect_false(auto$position[1] == auto$position[2])
})

test_that("automatic labels overlap less than a fixed side and clear their node", {
  nodes <- crowded_nodes()
  n <- length(nodes$x)
  place <- function(position) {
    cograph:::.place_node_labels(nodes$x, nodes$y, nodes$radius, nodes$width,
                                 nodes$height, rep(position, n))
  }
  auto <- place("auto")
  fixed <- vapply(c("above", "below", "left", "right"),
                  \(side) label_overlap(place(side), nodes$width, nodes$height),
                  numeric(1))
  expect_lt(label_overlap(auto, nodes$width, nodes$height), min(fixed) / 2)

  # No automatic label covers its own node: the point of the label box
  # nearest to the node center is at least one radius away.
  gap_x <- pmax(abs(auto$x - nodes$x) - nodes$width / 2, 0)
  gap_y <- pmax(abs(auto$y - nodes$y) - nodes$height / 2, 0)
  expect_true(all(sqrt(gap_x^2 + gap_y^2) >= nodes$radius))
  expect_true(all(auto$position %in% cograph:::.label_sides$position))
  expect_identical(auto, place("auto"))
})

test_that("placement follows a shift and a rescaling of the layout", {
  nodes <- crowded_nodes(25, seed = 9)
  place <- function(scale, shift) {
    cograph:::.place_node_labels(
      nodes$x * scale + shift, nodes$y * scale - shift, nodes$radius * scale,
      nodes$width * scale, nodes$height * scale, rep("auto", 25)
    )
  }
  base <- place(1, 0)
  moved <- place(3, 7)
  expect_identical(moved$position, base$position)
  expect_equal(moved$x, base$x * 3 + 7)
  expect_equal(moved$y, base$y * 3 - 7)
})

test_that("fixed labels keep their place and act as obstacles", {
  placed <- cograph:::.place_node_labels(
    x = c(0, 0, 1), y = c(0, 0.2, 1), radius = rep(0.05, 3),
    width = rep(0.3, 3), height = rep(0.1, 3),
    position = c("above", "auto", "center")
  )
  expect_identical(placed$position[c(1, 3)], c("above", "center"))
  expect_equal(c(placed$x[1], placed$y[1]), c(0, 0.06))
  expect_equal(c(placed$x[3], placed$y[3]), c(1, 1))
  # Node 1's label sits just below node 2, so node 2 does not choose "below".
  expect_false(placed$position[2] == "below")
})

test_that("labels stay inside the plot region when they can", {
  placed <- cograph:::.place_node_labels(
    x = 0.95, y = 0.5, radius = 0.02, width = 0.2, height = 0.05,
    position = "auto", bounds = c(0, 1, 0, 1)
  )
  expect_lte(placed$x + 0.1, 1)
})

test_that("bad input is refused and an empty network is handled", {
  expect_error(cograph:::.place_node_labels(1, 1, 0.1, 0.2, 0.1, "diagonal"))
  expect_error(cograph:::.place_node_labels(1:2, 1, 0.1, 0.2, 0.1, "auto"))
  expect_error(cograph:::.place_node_labels(1, NA_real_, 0.1, 0.2, 0.1, "auto"))
  empty <- cograph:::.place_node_labels(numeric(0), numeric(0), numeric(0),
                                        numeric(0), numeric(0), character(0))
  expect_identical(nrow(empty), 0L)
})

test_that("splot draws automatic labels where the placement puts them", {
  drawn <- list()
  local_mocked_bindings(
    draw_node_label_base = function(x, y, label, ...) {
      drawn[[length(drawn) + 1L]] <<- data.frame(x = x, y = y, label = label)
      invisible(NULL)
    },
    .package = "cograph"
  )
  adjacency <- matrix(1, 5, 5, dimnames = list(paste("Node", 1:5), paste("Node", 1:5)))
  diag(adjacency) <- 0
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  plotted <- splot(adjacency, layout = "circle", label_position = "auto")
  drawn <- do.call(rbind, drawn)
  nodes <- get_nodes(plotted)
  expect_identical(drawn$label, paste("Node", 1:5))
  # Every label is centered outside its node.
  from_node <- sqrt((drawn$x - nodes$plot_x)^2 + (drawn$y - nodes$plot_y)^2)
  expect_true(all(from_node > nodes$node_size))
})
