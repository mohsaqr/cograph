# label_halo: a soft halo around the node labels, off by default.

.halo_png <- function(...) {
  file <- tempfile(fileext = ".png")
  grDevices::png(file, 500, 500)
  splot(matrix(c(0, 0.6, 0.4, 0.5, 0, 0.5, 0.3, 0.7, 0), 3, dimnames = list(LETTERS[1:3], LETTERS[1:3])),
        labels = c("Alpha", "Beta", "Gamma"), ...)
  grDevices::dev.off()
  on.exit(unlink(file))
  unname(readBin(file, "raw", file.size(file)))
}

test_that("label_halo is off by default and changes the drawing when on", {
  skip_on_cran()
  plain <- .halo_png()
  expect_identical(.halo_png(label_halo = FALSE), plain)
  expect_false(identical(.halo_png(label_halo = TRUE), plain))
  # one value per node
  expect_false(identical(.halo_png(label_halo = c(TRUE, FALSE, FALSE)), .halo_png(label_halo = TRUE)))
})
