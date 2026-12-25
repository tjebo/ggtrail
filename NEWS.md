# ggtrail 0.1.0

First CRAN release.

* `geom_roundseg()` now draws descending segments in the right direction, and
  works in non-linear coordinates such as `coord_polar()`.
* `geom_colorpath()` now connects points in the order of the data and keeps all
  original points. Each colored stretch is drawn as one continuous line, without
  small gaps, and stretches have equal length along the path.
* `geom_colorpath()` no longer has an `n` argument, as it is not needed anymore.
* Removed `scale_color_craftfermenter()`, `scale_fill_craftfermenter()` and
  `guide_longticks()`.
* The license is now GPL-3.
