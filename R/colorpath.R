#' Paths with alternating colors
#'
#' @description Draws a path in a repeating sequence of colors, "just for the
#'   effect". Like [ggplot2::geom_path()], observations are connected in the
#'   order in which they appear in the data.
#' @details The path is cut into `n_seg` stretches of equal length. Length is
#'   measured relative to the ranges of the x and y scales, so that stretches
#'   look similar even if x and y have very different units. Each stretch
#'   is drawn as one continuous line. If a color changes exactly at a sharp
#'   corner, `lineend = "round"` closes the notch between the two colors.
#'
#'   Colors are set with `cols`; a `colour` aesthetic is ignored.
#' @name colorpath
#' @seealso The idea came from this Stack Overflow thread:
#'   <https://stackoverflow.com/a/70759994/7941188>, with thanks to user Henrik.
#' @inheritParams ggplot2::layer
#' @inheritParams ggplot2::geom_path
#' @param n_seg Number of colored stretches along each path.
#' @param cols Vector of colors, recycled along the path.
#' @return `geom_colorpath()` returns a ggplot2 layer that can be added to a
#'   plot. `StatColorPath` is the underlying ggproto object.
#' @examples
#' air_df <- data.frame(x = seq_along(AirPassengers), y = c(AirPassengers))
#'
#' ggplot(air_df, aes(x, y)) +
#'   geom_colorpath(cols = c("#E41A1C", "#377EB8", "#4DAF4A"))
#'
#' # points are connected in the order of the data
#' square <- data.frame(x = c(0, 1, 1, 0, 0), y = c(0, 0, 1, 1, 0))
#'
#' ggplot(square, aes(x, y)) +
#'   geom_colorpath(cols = c("#377EB8", "#FF7F00"), n_seg = 30, linewidth = 2)
NULL

#' @rdname colorpath
#' @format NULL
#' @usage NULL
#' @export
StatColorPath <- ggproto("StatColorPath", Stat,
  required_aes = c("x", "y"),
  compute_group = function(data, scales, n_seg = 20,
                           cols = c("black", "white")) {
    # measure length relative to the scale ranges, not in raw data units
    step <- sqrt(
      (diff(data$x) / scale_span(scales$x))^2 +
        (diff(data$y) / scale_span(scales$y))^2
    )
    # repeated points add no length and would break the interpolation
    keep <- c(TRUE, step > 0)
    x <- data$x[keep]
    y <- data$y[keep]
    if (length(x) < 2) {
      return(NULL)
    }
    pos <- c(0, cumsum(step[step > 0]))
    breaks <- seq(0, pos[length(pos)], length.out = n_seg + 1)
    cols <- rep_len(cols, n_seg)
    # a point that only differs from a break by rounding error would add a
    # tiny piece with a random direction, and the line end would be cut askew
    tol <- pos[length(pos)] * 1e-8

    stretches <- lapply(seq_len(n_seg), function(i) {
      from <- breaks[i]
      to <- breaks[i + 1]
      # keep the original points, so that corners are never cut
      at <- c(from, pos[pos > from + tol & pos < to - tol], to)
      data.frame(
        x = stats::approx(pos, x, xout = at, rule = 2)$y,
        y = stats::approx(pos, y, xout = at, rule = 2)$y,
        colour = cols[i],
        # unique within the panel: original groups are whole numbers
        group = data$group[1] + (i - 1) / n_seg
      )
    })
    do.call(rbind, stretches)
  }
)

# width of a position scale; 1 if there is no extent (e.g. a horizontal line)
scale_span <- function(scale) {
  span <- diff(range(as.numeric(scale$dimension())))
  if (is.finite(span) && span > 0) span else 1
}

#' @rdname colorpath
#' @export
geom_colorpath <- function(mapping = NULL, data = NULL, geom = "path",
                           position = "identity", ..., cols = c("black", "white"),
                           n_seg = 20, na.rm = FALSE, show.legend = NA,
                           inherit.aes = TRUE) {
  if (!is.numeric(n_seg) || length(n_seg) != 1 || is.na(n_seg) || n_seg < 1) {
    stop("`n_seg` must be a single number of at least 1.", call. = FALSE)
  }
  layer(
    stat = StatColorPath, data = data, mapping = mapping, geom = geom,
    position = position, show.legend = show.legend, inherit.aes = inherit.aes,
    params = list(na.rm = na.rm, cols = cols, n_seg = round(n_seg), ...)
  )
}
