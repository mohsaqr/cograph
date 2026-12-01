# Gephi Fruchterman-Reingold layout: equivalence with Gephi's goAlgo() and
# the invariants of the force model.

gephi_fixture <- function() {
  from <- c(1, 2, 3, 3, 4, 5, 6, 2, 7, 8, 9, 6, 10, 5)
  to <- c(2, 3, 1, 4, 5, 6, 4, 1, 8, 9, 7, 7, 11, 5)
  adjacency <- matrix(0, 12, 12)
  adjacency[cbind(from, to)] <- 1
  node <- seq_len(12)
  list(
    from = from, to = to,
    network = as_cograph(adjacency, directed = TRUE),
    initial = cbind(round(400 * sin(node * 1.7) + 13 * node, 4),
                    round(400 * cos(node * 2.3) - 7 * node, 4))
  )
}

# One pass of goAlgo(), written node by node and edge by edge as in the Java
# source. Independent of the matrix form used by the package.
gephi_pass_by_loops <- function(pos, from, to, area, gravity, speed) {
  n <- nrow(pos)
  dx <- numeric(n)
  dy <- numeric(n)
  max_displace <- sqrt(10000 * area) / 10
  k <- sqrt(10000 * area / (1 + n))
  for (a in seq_len(n)) {
    for (b in seq_len(n)) {
      if (a != b) {
        x_dist <- pos[a, 1] - pos[b, 1]
        y_dist <- pos[a, 2] - pos[b, 2]
        dist <- sqrt(x_dist^2 + y_dist^2)
        if (dist > 0) {
          repulsive <- k * k / dist
          dx[a] <- dx[a] + x_dist / dist * repulsive
          dy[a] <- dy[a] + y_dist / dist * repulsive
        }
      }
    }
  }
  for (e in seq_along(from)) {
    x_dist <- pos[from[e], 1] - pos[to[e], 1]
    y_dist <- pos[from[e], 2] - pos[to[e], 2]
    dist <- sqrt(x_dist^2 + y_dist^2)
    attractive <- dist * dist / k
    if (dist > 0) {
      dx[from[e]] <- dx[from[e]] - x_dist / dist * attractive
      dy[from[e]] <- dy[from[e]] - y_dist / dist * attractive
      dx[to[e]] <- dx[to[e]] + x_dist / dist * attractive
      dy[to[e]] <- dy[to[e]] + y_dist / dist * attractive
    }
  }
  for (i in seq_len(n)) {
    d <- sqrt(pos[i, 1]^2 + pos[i, 2]^2)
    gf <- 0.01 * k * gravity * d
    dx[i] <- dx[i] - gf * pos[i, 1] / d
    dy[i] <- dy[i] - gf * pos[i, 2] / d
  }
  dx <- dx * speed / 800
  dy <- dy * speed / 800
  for (i in seq_len(n)) {
    dist <- sqrt(dx[i]^2 + dy[i]^2)
    if (!is.na(dist) && dist > 0 && is.finite(dist)) {
      limited <- min(max_displace * (speed / 800), dist)
      pos[i, 1] <- pos[i, 1] + dx[i] / dist * limited
      pos[i, 2] <- pos[i, 2] + dy[i] / dist * limited
    }
  }
  pos
}

test_that("coordinates match the 32-bit reference of Gephi's goAlgo()", {
  # Reference: local_testing_and_equivalence/gephi_fr/ (the goAlgo() body
  # in 32-bit floats). Gephi computes in 32-bit floats, which carry about
  # seven significant digits; coordinates are of the order of 500, so the
  # two agree to about 1e-4 per pass and the tolerance is 0.01 units.
  reference <- list(
    "1" = c(409.100464, -76.7980728, -331.963715, 248.396652, 383.208496, -202.952606, -157.484589, 446.704803, 274.787018, -255.444489, 82.2632141, 554.998291, -272.395599, -57.7545853, 306.365021, -417.995667, 157.927948, 91.0723724, -418.877014, 305.056793, -172.54895, -282.250946, 317.936859, -395.601746),
    "25" = c(395.467682, -88.8778229, -331.686157, 218.414093, 354.187775, -228.590332, -167.594803, 422.15332, 252.174515, -276.525879, 55.4127159, 532.479919, -245.672333, -30.3398647, 326.009857, -419.003418, 150.412338, 106.53405, -407.865753, 322.250946, -152.845306, -260.908356, 331.301483, -375.783997),
    "500" = c(445.005524, -135.426254, -219.990936, 88.7084045, 156.374664, -426.038452, -226.691315, 335.384521, -17.749176, -396.335205, 67.1135864, 329.644623, -2.87105107, 101.128502, 386.641083, -439.62204, 67.6162109, 140.864761, -382.997986, 298.507751, -169.188034, -149.725845, 419.060669, -269.414032)
  )
  fixture <- gephi_fixture()
  expect_identical(nrow(get_edges(fixture$network)), length(fixture$from))
  largest_difference <- vapply(names(reference), function(passes) {
    result <- layout_gephi_fr(fixture$network, iterations = as.numeric(passes),
                              initial = fixture$initial)
    max(abs(c(result$x, result$y) - reference[[passes]]))
  }, numeric(1))
  expect_true(all(largest_difference < 0.01))
})

test_that("one pass equals the loop form of goAlgo()", {
  set.seed(11)
  n <- 30
  from <- sample(n, 70, replace = TRUE)
  to <- sample(n, 70, replace = TRUE)
  pos <- matrix(runif(2 * n, -500, 500), ncol = 2)
  pos[4, ] <- pos[9, ]  # two nodes on one spot
  pos[12, ] <- 0        # a node on the origin
  k <- sqrt(10000 * 10000 / (1 + n))
  for (speed in c(1, 40)) {
    fast <- cograph:::.gephi_fr_pass(pos, from, to, k, 1000, 10, speed)$pos
    slow <- gephi_pass_by_loops(pos, from, to, 10000, 10, speed)
    expect_equal(fast, slow, tolerance = 1e-10)
  }
  expect_identical(fast[12, ], c(0, 0))
})

test_that("a layout at rest is a fixed point of the Gephi pass", {
  fixture <- gephi_fixture()
  result <- layout_gephi_fr(fixture$network, initial = fixture$initial)
  expect_true(attr(result, "converged"))
  expect_gt(attr(result, "iterations"), 500)
  at_rest <- cbind(result$x, result$y)
  again <- gephi_pass_by_loops(at_rest, fixture$from, fixture$to, 10000, 10, 1)
  expect_lt(max(sqrt(rowSums((again - at_rest)^2))), 0.001)
})

test_that("gravity keeps the components of a disconnected network together", {
  fixture <- gephi_fixture()
  result <- layout_gephi_fr(fixture$network, initial = fixture$initial)
  k <- sqrt(10000 * 10000 / 13)
  radius <- sqrt(result$x^2 + result$y^2)
  # Components 10-11 and the isolated node 12 stay within the disc of the
  # main component instead of drifting away.
  expect_lt(max(radius[10:12]), 1.05 * max(radius[1:9]))
  expect_lt(max(radius), k)
})

test_that("the layout does not depend on node order, edge direction or rotation", {
  fixture <- gephi_fixture()
  base <- layout_gephi_fr(fixture$network, iterations = 300,
                          initial = fixture$initial)
  adjacency <- matrix(0, 12, 12)
  adjacency[cbind(fixture$from, fixture$to)] <- 1

  shuffle <- c(7, 3, 12, 1, 9, 5, 11, 2, 8, 6, 10, 4)
  shuffled <- layout_gephi_fr(
    as_cograph(adjacency[shuffle, shuffle], directed = TRUE),
    iterations = 300, initial = fixture$initial[shuffle, ]
  )
  expect_equal(shuffled$x, base$x[shuffle], tolerance = 1e-8)
  expect_equal(shuffled$y, base$y[shuffle], tolerance = 1e-8)

  reversed <- layout_gephi_fr(as_cograph(t(adjacency), directed = TRUE),
                              iterations = 300, initial = fixture$initial)
  expect_equal(reversed$x, base$x, tolerance = 1e-8)
  expect_equal(reversed$y, base$y, tolerance = 1e-8)

  quarter_turn <- cbind(-fixture$initial[, 2], fixture$initial[, 1])
  turned <- layout_gephi_fr(fixture$network, iterations = 300,
                            initial = quarter_turn)
  expect_equal(turned$x, -base$y, tolerance = 1e-8)
  expect_equal(turned$y, base$x, tolerance = 1e-8)
})

test_that("iterations, seed and the niter alias behave as documented", {
  fixture <- gephi_fixture()
  untouched <- layout_gephi_fr(fixture$network, iterations = 0,
                               initial = fixture$initial)
  expect_equal(cbind(untouched$x, untouched$y), fixture$initial)
  expect_identical(attr(untouched, "iterations"), 0L)

  expect_identical(
    layout_gephi_fr(fixture$network, niter = 40, initial = fixture$initial),
    layout_gephi_fr(fixture$network, iterations = 40, initial = fixture$initial)
  )

  set.seed(99)
  before <- .Random.seed
  first <- layout_gephi_fr(fixture$network, iterations = 20, seed = 5)
  expect_identical(.Random.seed, before)
  expect_identical(first, layout_gephi_fr(fixture$network, iterations = 20, seed = 5))
  start <- layout_gephi_fr(fixture$network, iterations = 0, seed = 5)
  expect_true(all(c(start$x, start$y) >= -490 & c(start$x, start$y) <= 510))

  empty <- layout_gephi_fr(as_cograph(matrix(0, 3, 3)), iterations = 5, seed = 1)
  expect_identical(dim(empty), c(3L, 2L))
  expect_true(all(is.finite(c(empty$x, empty$y))))
})

test_that("a layout stopped early warns and bad input raises a classed error", {
  fixture <- gephi_fixture()
  expect_warning(
    stopped <- layout_gephi_fr(fixture$network, initial = fixture$initial,
                               max_iterations = 50),
    class = "cograph_layout_not_converged"
  )
  expect_false(attr(stopped, "converged"))
  expect_identical(attr(stopped, "iterations"), 50L)

  bad <- "cograph_bad_layout_input"
  expect_error(layout_gephi_fr(fixture$network, area = 0), class = bad)
  expect_error(layout_gephi_fr(fixture$network, gravity = -1), class = bad)
  expect_error(layout_gephi_fr(fixture$network, speed = c(1, 2)), class = bad)
  expect_error(layout_gephi_fr(fixture$network, iterations = 2.5), class = bad)
  expect_error(layout_gephi_fr(fixture$network, tolerance = NA_real_), class = bad)
  expect_error(layout_gephi_fr(fixture$network, initial = fixture$initial[-1, ]),
               class = bad)
  expect_error(layout_gephi_fr(fixture$network, initial = data.frame(a = 1:12, b = 1)),
               class = bad)
})

test_that("splot draws the registered gephi layout", {
  expect_identical(get_layout("gephi"), layout_gephi_fr)
  expect_identical(get_layout("gephi_fr"), layout_gephi_fr)
  fixture <- gephi_fixture()
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  drawn <- splot(fixture$network, layout = "gephi", seed = 3)
  expect_identical(dim(drawn$meta$layout$coords), c(12L, 2L))
  expect_true(all(is.finite(drawn$meta$layout$coords)))
})
