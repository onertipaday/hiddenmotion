#' Default stick palette
#'
#' Reds, blues, yellow and orange, with sampling weights.
#'
#' @return A data frame with columns `col` (hex) and `weight`.
#' @examples
#' hm_palette()
#' # a custom two-colour palette
#' data.frame(col = c("#FFFFFF", "#FF8800"), weight = c(0.5, 0.5))
#' @export
hm_palette <- function() {
  data.frame(
    col = c("#D71E28", "#A0141E", "#2346D7", "#19289F", "#3C96E1", "#F0C828", "#F08C1E"),
    weight = c(0.20, 0.10, 0.22, 0.12, 0.14, 0.13, 0.09)
  )
}

#' Random stick field (pure given `seed`)
#'
#' @param field_w,field_h Size of the (wrapping) field in pixels.
#' @param density Sticks per square pixel.
#' @param length_range Min and max stick length in pixels.
#' @param widths Stick widths in pixels to sample from.
#' @param palette Data frame like [hm_palette()].
#' @param seed Integer seed; the global RNG state is left untouched.
#' @return Data frame with one row per stick: centre `x`, `y`, half-vector
#'   `hx`, `hy`, colour `col`, width `lwd`, draw-order key `z`.
#' @examples
#' s <- make_sticks(100, 100, density = 0.01, length_range = c(10, 20),
#'                  widths = 3, palette = hm_palette(), seed = 1)
#' nrow(s)
#' identical(s, make_sticks(100, 100, 0.01, c(10, 20), 3, hm_palette(), 1))
#' @export
make_sticks <- function(field_w, field_h, density, length_range, widths, palette, seed) {
  stopifnot(field_w > 0, field_h > 0, density > 0, length(length_range) == 2L,
            length_range[1] > 0, length_range[1] <= length_range[2], length(widths) >= 1L,
            all(c("col", "weight") %in% names(palette)))
  with_seed(seed, {
    n <- round(density * field_w * field_h)
    ang <- stats::runif(n, 0, pi)
    half <- stats::runif(n, length_range[1], length_range[2]) / 2
    shade <- stats::runif(n, 0.75, 1.1)
    base <- palette$col[sample.int(nrow(palette), n, replace = TRUE, prob = palette$weight)]
    data.frame(
      x = stats::runif(n, 0, field_w), y = stats::runif(n, 0, field_h),
      hx = half * cos(ang), hy = half * sin(ang),
      col = shade_cols(base, shade),
      lwd = widths[sample.int(length(widths), n, replace = TRUE)],
      z = stats::runif(n)
    )
  })
}

shade_cols <- function(cols, shade) {
  rgb <- t(grDevices::col2rgb(cols)) * shade
  grDevices::rgb(pmin(rgb, 255), maxColorValue = 255)
}

with_seed <- function(seed, expr) {
  old <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv()) else NULL
  on.exit(
    if (is.null(old)) rm(".Random.seed", envir = globalenv()) else assign(".Random.seed", old, envir = globalenv())
  )
  set.seed(seed)
  expr
}

#' Screen positions of a wrapped, translated stick field (pure)
#'
#' @param sticks Output of [make_sticks()].
#' @param shift_x,shift_y Translation in pixels.
#' @param margin Off-screen band in pixels; the field spans
#'   `(width + 2 * margin) x (height + 2 * margin)`.
#' @param width,height Canvas size.
#' @return Data frame with columns `x`, `y` (screen coordinates).
#' @examples
#' s <- make_sticks(120, 120, 0.01, c(10, 20), 3, hm_palette(), 1)
#' p <- stick_positions(s, shift_x = -37, shift_y = 0, margin = 10,
#'                      width = 100, height = 100)
#' range(p$x)
#' @export
stick_positions <- function(sticks, shift_x, shift_y, margin, width, height) {
  data.frame(
    x = (sticks$x + shift_x) %% (width + 2 * margin) - margin,
    y = (sticks$y + shift_y) %% (height + 2 * margin) - margin
  )
}

in_mask <- function(mask, x, y) {
  h <- nrow(mask)
  w <- ncol(mask)
  on <- x >= 0 & x < w & y >= 0 & y < h
  out <- logical(length(x))
  out[on] <- mask[cbind(floor(y[on]) + 1L, floor(x[on]) + 1L)]
  out
}
