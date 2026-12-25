draw <- function(p) {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  print(p)
}

# end points in points, after shortening, of a line drawn on a 7 x 7 inch page
shortened <- function(x, y, lwd) {
  grDevices::pdf(NULL, width = 7, height = 7)
  on.exit(grDevices::dev.off())
  grob <- grid::polylineGrob(x, y, id = rep(1, length(x)),
    default.units = "inches", gp = grid::gpar(lwd = lwd))
  class(grob) <- c("roundseg", class(grob))
  out <- grid::makeContent(grob)
  list(x = as.numeric(out$x) / 72.27, y = as.numeric(out$y) / 72.27)
}

test_that("segments keep their direction", {
  # half the line width is 0.5 inches
  expect_equal(shortened(c(1, 4), c(5, 1), 96), list(x = c(1.3, 3.7), y = c(4.6, 1.4)))
  expect_equal(shortened(c(4, 1), c(1, 5), 96), list(x = c(3.7, 1.3), y = c(1.4, 4.6)))
  expect_equal(shortened(c(1, 4), c(1, 5), 96), list(x = c(1.3, 3.7), y = c(1.4, 4.6)))
})

test_that("segments shorter than their line width collapse to the midpoint", {
  expect_equal(shortened(c(1, 1.5), c(1, 1), 96), list(x = c(1.25, 1.25), y = c(1, 1)))
  expect_equal(shortened(c(1, 1), c(1, 1), 96), list(x = c(1, 1), y = c(1, 1)))
})

test_that("geom_roundseg draws in linear and polar coordinates", {
  df <- data.frame(x = 0, xend = 1, y = 1:2, yend = 2:1, w = c(2, 10))
  p <- ggplot(df, aes(x, y, xend = xend, yend = yend, linewidth = w)) +
    geom_roundseg(arrow = grid::arrow())
  expect_no_error(draw(p))
  expect_no_error(draw(p + coord_polar()))
})

test_that("missing values are removed with a warning", {
  df <- data.frame(x = 0, xend = c(1, NA), y = 1:2)
  p <- ggplot(df, aes(x, y, xend = xend, yend = y))
  expect_warning(draw(p + geom_roundseg()), "Removed 1 row")
  expect_no_warning(draw(p + geom_roundseg(na.rm = TRUE)))
})

test_that("xend or yend can be left out", {
  # yend is only optional in newer versions of ggplot2
  skip_if_not("xend|yend" %in% GeomSegment$required_aes)
  df <- data.frame(x = 1:2, y = 1:2, end = 3)
  same <- function(short, full) {
    expect_equal(layer_grob(short)[[1]][c("x", "y", "id")],
                 layer_grob(full)[[1]][c("x", "y", "id")])
  }
  p <- ggplot(df, aes(x, y))
  same(p + geom_roundseg(aes(xend = end)), p + geom_roundseg(aes(xend = end, yend = y)))
  same(p + geom_roundseg(aes(yend = end)), p + geom_roundseg(aes(xend = x, yend = end)))
})
