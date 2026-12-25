square <- data.frame(x = c(0, 1, 1, 0, 0), y = c(0, 0, 1, 1, 0))

test_that("points are connected in data order and corners are kept", {
  d <- layer_data(ggplot(square, aes(x, y)) + geom_colorpath(n_seg = 7))
  on_edge <- d$x %in% c(0, 1) | d$y %in% c(0, 1)
  expect_true(all(on_edge))
  corners <- paste(square$x, square$y)
  found <- paste(d$x, d$y)
  expect_equal(found[found %in% corners], corners)
})

test_that("each stretch is one group with one color, and stretches connect", {
  d <- layer_data(ggplot(square, aes(x, y)) +
    geom_colorpath(cols = c("red", "blue", "green"), n_seg = 8))
  runs <- split(d, d$group)
  expect_length(runs, 8)
  expect_equal(
    unname(vapply(runs, function(r) unique(r$colour), "")),
    rep_len(c("red", "blue", "green"), 8)
  )
  for (i in 1:7) {
    expect_equal(tail(runs[[i]]$x, 1), runs[[i + 1]]$x[1])
    expect_equal(tail(runs[[i]]$y, 1), runs[[i + 1]]$y[1])
  }
})

test_that("groups are not mixed up", {
  df <- data.frame(x = rep(1:3, 2), y = c(1:3, 3:1), g = rep(c("a", "b"), each = 3))
  d <- layer_data(ggplot(df, aes(x, y, group = g)) + geom_colorpath(n_seg = 5))
  expect_length(unique(d$group), 10)
})

test_that("straight, repeated and single points work", {
  flat <- data.frame(x = c(1, 2, 2, 3), y = 1)
  d <- layer_data(ggplot(flat, aes(x, y)) + geom_colorpath(n_seg = 4))
  expect_equal(range(d$x), c(1, 3))
  expect_false(anyNA(d$x))
  expect_no_error(layer_data(ggplot(flat[1, ], aes(x, y)) + geom_colorpath()))
})

test_that("n_seg is validated", {
  expect_error(geom_colorpath(n_seg = 0), "n_seg")
})

test_that("breaks that coincide with data points do not add tiny pieces", {
  df <- data.frame(x = seq(2, 10, 2), y = seq(4, 20, 4))
  d <- layer_data(ggplot(df, aes(x, y)) + geom_colorpath(n_seg = 20))
  steps <- unlist(lapply(split(d, d$group), function(g) diff(g$x)))
  expect_gt(min(steps), 0.01)
})
