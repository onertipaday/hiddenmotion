#' Build an illusion scene (pure)
#'
#' Fits the silhouette masks to the canvas, draws the two stick fields and
#' fixes the timing. The scene is an immutable list consumed by [hm_frame()]
#' and [hm_render()]; it holds everything needed to render any frame.
#'
#' Background and figure are statistically identical stick fields. The
#' background scrolls left by a whole number of field widths over the clip
#' ("laps"), the figure stays put, and each stick belongs whole to one field
#' according to whether its centre falls inside the mask.
#'
#' @param masks List of logical matrices, e.g. from [read_masks()].
#' @param width,height Output size in pixels.
#' @param fps Output frames per second.
#' @param duration Clip length in seconds.
#' @param speed Background speed in pixels per second, rounded so the
#'   background makes whole laps. The default moves about 6.7 px per frame at
#'   1080 px, scaled with canvas size like the sticks: steps much longer than
#'   the sticks weaken the motion percept.
#' @param figure_scale Fraction of the canvas the figure may occupy.
#' @param mask_fps Playback rate of animated input frames (ignored for a
#'   single mask).
#' @param density Sticks per square pixel, per field. The default gives the
#'   same coverage (total stick area about equal to the canvas area, per
#'   field) at any canvas size: 0.0115 at 1080 px.
#' @param stick_length Min and max stick length in pixels.
#' @param stick_widths Stick widths in pixels to sample from.
#' @param palette Data frame like [hm_palette()].
#' @param seed Integer seed for the stick fields.
#' @param seamless If `TRUE` (default), stop unless the clip closes the
#'   animation cycle exactly, and say which durations would. `FALSE` allows a
#'   non-seamless clip, e.g. for a quick preview.
#' @return A list of class `hm_scene`.
#' @examples
#' runner <- read_masks(hm_example("runner"))
#' sc <- hm_scene(runner, width = 270, height = 270, fps = 30, duration = 2,
#'                mask_fps = 15)
#' sc
#' @export
hm_scene <- function(masks, width = 1080, height = 1080, fps = 60, duration = 12,
                     speed = 400 * min(width, height) / 1080 * fps / 60,
                     figure_scale = 0.8, mask_fps = 30,
                     density = 1.01 / (mean(stick_length) * mean(stick_widths)),
                     stick_length = c(14, 30) * min(width, height) / 1080,
                     stick_widths = pmax(1, round(c(3, 4, 4, 5) * min(width, height) / 1080)),
                     palette = hm_palette(), seed = 1L, seamless = TRUE) {
  stopifnot(is.list(masks), length(masks) >= 1L, all(vapply(masks, is.logical, TRUE)))
  check_positive(width, height, fps, duration, speed, mask_fps)
  n_frames <- as.integer(round(duration * fps))
  if (n_frames < 2L) stop("`duration * fps` must give at least 2 frames.", call. = FALSE)

  fitted <- fit_masks(masks, width, height, figure_scale)
  margin <- ceiling(max(stick_length) / 2) + max(stick_widths)
  field_w <- width + 2 * margin
  field_h <- height + 2 * margin
  laps <- max(1L, as.integer(round(speed * n_frames / fps / field_w)))
  timing <- loop_period(n_frames, laps, length(fitted), mask_fps, fps)
  # the background period always divides n_frames, so only the animation can fail to close
  if (n_frames %% timing$period != 0L) {
    if (seamless) stop(not_seamless_msg(n_frames, timing$mask, fps), call. = FALSE)
    timing$period <- n_frames
  }

  bg <- make_sticks(field_w, field_h, density, stick_length, stick_widths, palette, seed)
  fg <- make_sticks(field_w, field_h, density, stick_length, stick_widths, palette, seed + 1L)
  sticks <- rbind(cbind(bg, figure = FALSE), cbind(fg, figure = TRUE))
  sticks <- sticks[order(sticks$z), setdiff(names(sticks), "z")]   # draw order fixed once
  rownames(sticks) <- NULL

  # figure sticks never move: their membership per mask is computed once
  fx <- sticks$x[sticks$figure] - margin
  fy <- sticks$y[sticks$figure] - margin
  fg_keep <- lapply(fitted, function(m) in_mask(m, fx, fy))

  structure(list(
    width = as.integer(width), height = as.integer(height), fps = fps,
    n_frames = n_frames, period = timing$period, laps = laps,
    mask_ratio = timing$mask_ratio, margin = margin, field_w = field_w, field_h = field_h,
    sticks = sticks, masks = fitted, fg_keep = fg_keep
  ), class = "hm_scene")
}

#' @export
print.hm_scene <- function(x, ...) {
  cat(sprintf("<hm_scene> %dx%d, %d frames at %s fps (%.2f s), %d mask frame(s)\n",
              x$width, x$height, x$n_frames, format(x$fps), x$n_frames / x$fps, length(x$masks)))
  cat(sprintf("  loop period %d frames, rendered once and repeated %d time(s); %d background lap(s); %d sticks\n",
              x$period, x$n_frames %/% x$period, x$laps, nrow(x$sticks)))
  invisible(x)
}

#' Loop period of a clip (pure)
#'
#' The background repeats every `n_frames / gcd(n_frames, laps)` frames. An
#' animation of `n_masks` frames played at `mask_fps / fps = a / b` (lowest
#' terms) repeats every `b * n_masks / gcd(a, n_masks)` frames; a single mask
#' has period 1. The clip repeats with the least common multiple of the two.
#'
#' @param n_frames Frames in the clip.
#' @param laps Whole background laps over the clip.
#' @param n_masks Number of mask frames.
#' @param mask_fps,fps Mask playback rate and output frame rate.
#' @return List with `background`, `mask`, `period` (frames) and
#'   `mask_ratio` (integer `c(a, b)`).
#' @examples
#' loop_period(720, laps = 4, n_masks = 1, mask_fps = 30, fps = 60)$period   # 180
#' loop_period(720, laps = 4, n_masks = 12, mask_fps = 30, fps = 60)$period  # 360
#' @export
loop_period <- function(n_frames, laps, n_masks, mask_fps, fps) {
  ratio <- as_fraction(mask_fps / fps)
  p_bg <- n_frames %/% gcd(n_frames, laps)
  p_mask <- if (n_masks == 1L) 1L else ratio[2] * n_masks %/% gcd(ratio[1], n_masks)
  list(background = as.integer(p_bg), mask = as.integer(p_mask),
       period = as.integer(lcm(p_bg, p_mask)), mask_ratio = ratio)
}

#' Segments to draw in one frame (pure)
#'
#' Background sticks are kept where their centre is outside the mask, figure
#' sticks where it is inside, so every stick is whole and stick density is
#' the same everywhere. Drawing order is the scene's fixed order.
#'
#' @param scene An [hm_scene()].
#' @param f Frame index, from 0.
#' @return Data frame `x0, y0, x1, y1, col, lwd`, in drawing order.
#' @examples
#' sc <- hm_scene(read_masks(hm_example("cat")), width = 200, height = 200,
#'                fps = 30, duration = 2, mask_fps = 45)
#' head(frame_segments(sc, 0))
#' @export
frame_segments <- function(scene, f) {
  s <- scene$sticks
  f <- as.integer(f) %% scene$period
  shift <- ((scene$laps * f) %% scene$n_frames) * scene$field_w / scene$n_frames
  mi <- (f * scene$mask_ratio[1]) %/% scene$mask_ratio[2] %% length(scene$masks) + 1L

  bgi <- which(!s$figure)
  bx <- (s$x[bgi] - shift) %% scene$field_w - scene$margin
  by <- s$y[bgi] - scene$margin
  keep <- logical(nrow(s))
  keep[bgi] <- !in_mask(scene$masks[[mi]], bx, by)
  keep[s$figure] <- scene$fg_keep[[mi]]

  x <- s$x - scene$margin
  x[bgi] <- bx
  y <- s$y - scene$margin
  data.frame(x0 = (x - s$hx)[keep], y0 = (y - s$hy)[keep],
             x1 = (x + s$hx)[keep], y1 = (y + s$hy)[keep],
             col = s$col[keep], lwd = s$lwd[keep])
}

# ---- helpers (pure) ---------------------------------------------------------
gcd <- function(a, b) {
  a <- as.integer(a); b <- as.integer(b)
  while (b != 0L) { t <- b; b <- a %% b; a <- t }
  a
}

lcm <- function(a, b) as.integer(a / gcd(a, b) * b)

as_fraction <- function(x, max_den = 10000L) {
  for (d in seq_len(max_den)) {
    n <- round(x * d)
    if (abs(x * d - n) < 1e-9) return(as.integer(c(n, d) / gcd(n, d)))
  }
  stop(sprintf("Cannot express the rate ratio %g as a fraction; use simpler `mask_fps`/`fps`.", x), call. = FALSE)
}

not_seamless_msg <- function(n_frames, mask_period, fps) {
  lo <- max(mask_period, mask_period * (n_frames %/% mask_period))
  hi <- mask_period * (n_frames %/% mask_period + 1L)
  sprintf(paste0("The clip (%d frames) does not close the animation cycle (%d frames), ",
                 "so it would not loop seamlessly. Use duration = %s or %s s, change `mask_fps`, ",
                 "or set seamless = FALSE."),
          n_frames, mask_period, format(lo / fps), format(hi / fps))
}

check_positive <- function(...) {
  args <- list(...)
  nm <- vapply(substitute(list(...))[-1], deparse, "")
  bad <- !vapply(args, function(v) is.numeric(v) && length(v) == 1L && is.finite(v) && v > 0, TRUE)
  if (any(bad)) stop(sprintf("`%s` must be a single positive number.", nm[bad][1]), call. = FALSE)
}
