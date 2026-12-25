
<!-- README.md is generated from README.Rmd. Please edit that file -->

# ggtrail

<!-- badges: start -->

<!-- badges: end -->

Additional line and segment geoms for
[ggplot2](https://ggplot2.tidyverse.org).

## Features

- **geom_roundseg**: Make round segments that start and end where they
  should.
- **geom_colorpath**: Lines with alternating colors.

## Installation

You can install the development version from
[GitHub](https://github.com/) with:

``` r
# install.packages("devtools")
devtools::install_github("tjebo/ggtrail")
```

### Examples

#### geom_roundseg

Make round segments that start and end where they should. Big shoutout
to [Allan Cameron](https://github.com/AllanCameron) who created this
amazing geom [on Stack
Overflow](https://stackoverflow.com/questions/77494430/how-to-draw-segment-with-round-end-that-does-not-extend-beyond-values/77496853#77496853).
There were only minor modifications needed for this package.

``` r
df_hor <- data.frame(
  x = 0, xend = 1, y = 1:3, yend = 1:3,
  linewidth = c(2, 30, 6)
)

## Works with different thickness
ggplot(df_hor, aes(x, y)) +
  geom_vline(xintercept = c(0, 1), lty = 2, linewidth = .2) +
  geom_roundseg(aes(xend = xend, yend = yend, linewidth = linewidth),
    alpha = 0.5
  ) +
  scale_linewidth_identity()
```

<img src="man/figures/README-unnamed-chunk-2-1.png" alt="" width="100%" />

``` r

## Rising and falling segments also end at their values
df_slope <- data.frame(
  x = 0, xend = 1, y = c(1, 2, 3, 4), yend = c(4, 3, 2, 1),
  direction = c("rising", "rising", "falling", "falling")
)

ggplot(df_slope, aes(x, y, xend = xend, yend = yend)) +
  geom_roundseg(aes(color = direction), linewidth = 8, alpha = 0.6) +
  geom_point() +
  geom_point(aes(xend, yend)) +
  theme(legend.position = "bottom")
```

<img src="man/figures/README-unnamed-chunk-2-2.png" alt="" width="100%" />

``` r

## It works in polar coordinates, too
df_polar <- data.frame(
  activity = c("Move", "Exercise", "Stand"),
  ring = 3:1, value = c(0.85, 0.6, 0.7)
)

ggplot(df_polar, aes(x = 0, y = ring, xend = value, yend = ring)) +
  geom_roundseg(aes(xend = 1), linewidth = 9, color = "grey90") +
  geom_roundseg(aes(color = activity), linewidth = 9) +
  scale_x_continuous(limits = c(0, 1), labels = NULL) +
  scale_y_continuous(limits = c(-0.5, 3.5), breaks = NULL) +
  coord_polar() +
  labs(x = NULL, y = NULL, color = NULL) +
  theme_void()
```

<img src="man/figures/README-unnamed-chunk-2-3.png" alt="" width="100%" />

``` r

## For example, this can be used to make nice looking rotas
rota <- structure(list(day = structure(c(3L, 6L, 7L, 5L, 2L, 1L, 5L, 
5L, 7L, 1L, 2L, 3L, 4L, 1L), levels = c("Sunday", "Saturday", "Friday", "Thursday", "Wednesday", "Tuesday", 
"Monday"), class = "factor"), 
    on = c(17.5, 7.5, 17.5, 6.5, NA, 11.5, 17.5, 21.3, 13.5, 
    15.5, NA, 19, 7.5, 7.5), off = c(18.5, 18.75, 22.5, 7.5, 
    NA, 14.75, 18.5, 22.75, 14.75, 19.75, NA, 19.75, 15.75, 
    10.75)), class = "data.frame")

ggplot(rota) +
  geom_roundseg(aes(y = day, yend = day, x = on, xend = off),
    color = "darkred", linewidth = 4, na.rm = T
  ) +
  scale_x_continuous(limits = c(min(rota$on), 24), expand = c(0, 0), breaks = seq(0, 24, 4)) +
  labs(y = NULL, x = NULL) +
  cowplot::theme_minimal_vgrid()
```

<img src="man/figures/README-unnamed-chunk-2-4.png" alt="" width="100%" />

#### geom_colorpath

``` r
library(patchwork)

dat <- data.frame(x = seq(2,10, 2), y = seq(4,20, 4))

p1 <- ggplot(dat, aes(x = x, y = y)) +
  geom_colorpath(linewidth = 2)+
  ggtitle("Default colors")

p2 <- ggplot(dat, aes(x, y)) +
  geom_colorpath(linewidth = 2,
        cols = c("lightblue", "darkblue"))+
  ggtitle("Two colors")

p3 <- ggplot(dat, aes(x, y)) +
  geom_colorpath(linewidth = 2, 
    cols = c("darkred", "darkblue", "lightblue"))+
  ggtitle("Three colors")

p4 <- ggplot(dat, aes(x, y)) +
  geom_colorpath(linewidth = 2, 
                 cols = c("darkred", "darkblue", "lightblue", "white"))+
  ggtitle("Four colors")

wrap_plots(mget(ls(pattern = "p[1-9]")))
```

<img src="man/figures/README-geom_colorpath-1.png" alt="" width="100%" />

``` r

air_df <- data.frame(x = 1: length(AirPassengers), y = c(AirPassengers))

a1 <- ggplot(air_df, aes(x, y)) +
  geom_colorpath(cols = c("darkred", "darkblue", "lightblue"))+
  ggtitle("Works also with more complex curves")

a2 <- ggplot(air_df, aes(x, y)) +
  geom_colorpath(cols = c("darkred", "darkblue", "lightblue"), n_seg = 150)+
  ggtitle("... more color segments")

a1 / a2
```

<img src="man/figures/README-geom_colorpath-2.png" alt="" width="100%" />

## License

GPL-3. `geom_roundseg()` is adapted from Allan Cameron’s Stack Overflow
answer, which was published under CC BY-SA 4.0.
