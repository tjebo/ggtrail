#' Round segments that end where they should
#'
#' @description Like [ggplot2::geom_segment()] with `lineend = "round"`, but
#'   the round ends do not extend beyond the actual values.
#' @details Segments are shortened by half their line width at both ends when
#'   the plot is drawn. A segment that is shorter than its line width is drawn as
#'   a dot at its midpoint, and will extend beyond the values.
#'
#'   For horizontal or vertical segments, `yend` or `xend` can be left out. This is
#'   also the way to dodge them, because [ggplot2::position_dodge()] does not
#'   move the end points.
#' @name roundsegment
#' @author Allan Cameron, with modifications by Tjebo Heeren
#' @seealso The original code is from this Stack Overflow answer:
#'   <https://stackoverflow.com/a/77496853>
#' @inheritParams ggplot2::layer
#' @inheritParams ggplot2::geom_segment
#' @return `geom_roundseg()` returns a ggplot2 layer that can be added to a
#'   plot. `GeomRoundseg` is the underlying ggproto object.
#' @examples
#' df <- data.frame(x = 0, xend = 1, y = 1:3, yend = c(1, 3, 2))
#'
#' ggplot(df, aes(x, y)) +
#'   geom_vline(xintercept = c(0, 1), lty = 2) +
#'   geom_roundseg(aes(xend = xend, yend = yend), linewidth = 6, alpha = 0.5) +
#'   geom_point() +
#'   geom_point(aes(xend, yend))
NULL

#' @rdname roundsegment
#' @format NULL
#' @usage NULL
#' @export
GeomRoundseg <- ggproto("GeomRoundseg", GeomSegment,
  draw_panel = function(data, panel_params, coord, arrow = NULL,
                        arrow.fill = NULL, linejoin = "round", na.rm = FALSE) {
    # as in geom_segment(), either xend or yend can be left out
    if (is.null(data$xend)) data$xend <- data$x
    if (is.null(data$yend)) data$yend <- data$y
    data <- remove_missing(
      data,
      na.rm = na.rm,
      vars = c("x", "y", "xend", "yend", "linetype", "linewidth"),
      name = "geom_roundseg"
    )
    if (nrow(data) == 0) {
      return(zeroGrob())
    }

    # one polyline per segment. Two points in linear coordinates, but a curve
    # with many points in others, such as coord_polar()
    n <- nrow(data)
    ends <- data[rep(seq_len(n), each = 2), ]
    is_end <- rep(c(FALSE, TRUE), n)
    ends$x[is_end] <- data$xend
    ends$y[is_end] <- data$yend
    ends$xend <- ends$yend <- NULL
    ends$group <- rep(seq_len(n), each = 2)
    ends <- coord_munch(coord, ends, panel_params)

    first <- ends[!duplicated(ends$group), ]
    if (is.null(arrow.fill)) {
      arrow.fill <- first$colour
    }
    grob <- grid::polylineGrob(
      ends$x, ends$y,
      id = ends$group, default.units = "native", arrow = arrow,
      gp = grid::gpar(
        col = alpha(first$colour, first$alpha),
        fill = alpha(arrow.fill, first$alpha),
        lwd = first$linewidth * .pt,
        lty = first$linetype,
        lineend = "round",
        linejoin = linejoin
      )
    )
    class(grob) <- c("roundseg", class(grob))
    grob
  }
)

#' @rdname roundsegment
#' @export
geom_roundseg <- function(mapping = NULL, data = NULL, stat = "identity",
                          position = "identity", ..., arrow = NULL,
                          arrow.fill = NULL, linejoin = "round", na.rm = FALSE,
                          show.legend = NA, inherit.aes = TRUE) {
  layer(
    data = data, mapping = mapping, stat = stat, geom = GeomRoundseg,
    position = position, show.legend = show.legend, inherit.aes = inherit.aes,
    params = list(
      arrow = arrow, arrow.fill = arrow.fill, linejoin = linejoin,
      na.rm = na.rm, ...
    )
  )
}

# The space taken up by the round ends is only known in absolute units, so the
# lines are shortened when the plot is drawn.
#' @importFrom grid makeContent
#' @export
makeContent.roundseg <- function(x) {
  px <- grid::convertX(x$x, "points", valueOnly = TRUE)
  py <- grid::convertY(x$y, "points", valueOnly = TRUE)
  ids <- unique(x$id)
  # lwd is in 1/96 inch, there are 72.27 points per inch
  radius <- rep_len(x$gp$lwd / 96 * 72.27 / 2, length(ids))

  lines <- lapply(seq_along(ids), function(i) {
    here <- x$id == ids[i]
    line <- shorten_line(px[here], py[here], radius[i])
    line$id <- rep(ids[i], length(line$x))
    line
  })
  x$x <- grid::unit(unlist(lapply(lines, `[[`, "x")), "points")
  x$y <- grid::unit(unlist(lapply(lines, `[[`, "y")), "points")
  x$id <- unlist(lapply(lines, `[[`, "id"))
  x
}

# cut `by` off both ends of a line, but never more than half of its length
shorten_line <- function(x, y, by) {
  step <- sqrt(diff(x)^2 + diff(y)^2)
  keep <- c(TRUE, step > 0)
  if (sum(keep) < 2) {
    return(list(x = x, y = y))
  }
  x <- x[keep]
  y <- y[keep]
  pos <- c(0, cumsum(step[step > 0]))
  total <- pos[length(pos)]
  by <- min(by, total / 2)
  # skip points that only differ from the new ends by rounding error
  tol <- total * 1e-8
  at <- c(by, pos[pos > by + tol & pos < total - by - tol], total - by)
  list(
    x = stats::approx(pos, x, xout = at, rule = 2)$y,
    y = stats::approx(pos, y, xout = at, rule = 2)$y
  )
}
