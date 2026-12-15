#' Build an illusion scene (pure)
#'
#' Fits the silhouette masks to the canvas, draws the two stick fields and
#' fixes the timing. The scene is an immutable list consumed by [hm_frame()]
#' and [hm_render()]; it holds everything needed to render any frame.
#'
#' Background and figure are statistically identical stick fields, and each
#' stick belongs whole to one field according to whether its centre falls
#' inside the mask. The background scrolls left by a whole number of field
#' widths over the clip ("laps"). The figure field moves according to
#' `figure_motion`:
#'
#' * `"static"`: the figure's sticks stay put, like a camera tracking a
#'   runner. The figure is defined by the background sliding past it.
#' * `"opposite"`: the figure's sticks scroll right while the background
#'   scrolls left, doubling the speed difference at the figure's edges; thin
#'   parts (legs, tail) show less than with `"static"` (measured in the
#'   vignette, section 4).
#' * `"travel"`: the figure moves right across the canvas, its sticks moving
#'   with it, and re-enters on the left. With `speed = 0` the background is
#'   still, and only the figure moves.
#'
#' The silhouettes bundled with the package face right, so these directions
#' match their gait.
#'
#' @param masks List of logical matrices, e.g. from [read_masks()].
#' @param width,height Output size in pixels.
#' @param fps Output frames per second.
#' @param duration Clip length in seconds.
#' @param speed Background speed in pixels per second, rounded so the
#'   background makes whole laps. The default moves about 6.7 px per frame at
#'   1080 px, scaled with canvas size like the sticks: steps much longer than
#'   the sticks weaken the motion percept. `0` keeps the background still
#'   (only with a moving figure field).
#' @param figure_motion `"static"`, `"opposite"` or `"travel"` (see Details).
#' @param figure_speed Speed of the figure field in pixels per second for
#'   `"opposite"` and `"travel"`, rounded to whole laps (a lap of `"travel"`
#'   is the canvas width plus the figure's width). Same default as `speed`.
#' @param figure_scale Fraction of the canvas the figure may occupy.
#' @param mask_fps Playback rate of animated input frames (ignored for a
#'   single mask).
#' @param morph Frames per input frame: values above 1 insert `morph - 1`
#'   interpolated silhouettes between consecutive frames ([morph_masks()]),
#'   played at `mask_fps * morph`, so the cycle keeps its duration but moves
#'   more smoothly. Useful up to `fps / mask_fps`.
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
#' # the runner crossing a still background, with smoothed motion
#' hm_scene(runner, width = 270, height = 270, fps = 30, duration = 2,
#'          mask_fps = 15, figure_motion = "travel", speed = 0, morph = 2)
#' @export
hm_scene <- function(masks, width = 1080, height = 1080, fps = 60, duration = 12,
                     speed = 400 * min(width, height) / 1080 * fps / 60,
                     figure_motion = c("static", "opposite", "travel"),
                     figure_speed = 400 * min(width, height) / 1080 * fps / 60,
                     figure_scale = 0.8, mask_fps = 30, morph = 1L,
                     density = 1.01 / (mean(stick_length) * mean(stick_widths)),
                     stick_length = c(14, 30) * min(width, height) / 1080,
                     stick_widths = pmax(1, round(c(3, 4, 4, 5) * min(width, height) / 1080)),
                     palette = hm_palette(), seed = 1L, seamless = TRUE) {
  stopifnot(is.list(masks), length(masks) >= 1L, all(vapply(masks, is.logical, TRUE)))
  figure_motion <- match.arg(figure_motion)
  check_positive(width, height, fps, duration, mask_fps)
  check_speeds(speed, figure_speed, figure_motion)
  morph <- check_morph(morph)
  n_frames <- as.integer(round(duration * fps))
  if (n_frames < 2L) stop("`duration * fps` must give at least 2 frames.", call. = FALSE)

  fitted <- morph_masks(fit_masks(masks, width, height, figure_scale), morph)
  rate <- if (length(masks) == 1L) mask_fps else mask_fps * morph
  margin <- ceiling(max(stick_length) / 2) + max(stick_widths)
  field_w <- width + 2 * margin
  field_h <- height + 2 * margin
  # a lap of a travelling figure: from fully off the left edge to fully off the right one
  travel_w <- width + bbox_size(fitted)[2] + 2 * margin
  laps <- whole_laps(speed, n_frames / fps, field_w)
  figure_laps <- switch(figure_motion, static = 0L,
                        opposite = whole_laps(figure_speed, n_frames / fps, field_w),
                        travel = whole_laps(figure_speed, n_frames / fps, travel_w))
  timing <- loop_period(n_frames, laps, length(fitted), rate, fps, figure_laps)
  # background and figure periods divide n_frames, so only the animation can fail to close
  if (n_frames %% timing$period != 0L) {
    if (seamless) stop(not_seamless_msg(n_frames, timing$mask, fps), call. = FALSE)
    timing$period <- n_frames
  }

  bg <- make_sticks(field_w, field_h, density, stick_length, stick_widths, palette, seed)
  fg <- make_sticks(field_w, field_h, density, stick_length, stick_widths, palette, seed + 1L)
  sticks <- rbind(cbind(bg, figure = FALSE), cbind(fg, figure = TRUE))
  sticks <- sticks[order(sticks$z), setdiff(names(sticks), "z")]   # draw order fixed once
  rownames(sticks) <- NULL

  # unless the figure field scrolls past the mask, a figure stick's membership
  # depends only on the mask frame: computed once
  fg_keep <- if (figure_motion == "opposite") NULL else {
    fx <- sticks$x[sticks$figure] - margin
    fy <- sticks$y[sticks$figure] - margin
    lapply(fitted, function(m) in_mask(m, fx, fy))
  }

  structure(list(
    width = as.integer(width), height = as.integer(height), fps = fps,
    n_frames = n_frames, period = timing$period, laps = laps,
    figure_motion = figure_motion, figure_laps = figure_laps, travel_w = travel_w,
    mask_ratio = timing$mask_ratio, margin = margin, field_w = field_w, field_h = field_h,
    sticks = sticks, masks = fitted, fg_keep = fg_keep
  ), class = "hm_scene")
}

#' @export
print.hm_scene <- function(x, ...) {
  cat(sprintf("<hm_scene> %dx%d, %d frames at %s fps (%.2f s), %d mask frame(s)\n",
              x$width, x$height, x$n_frames, format(x$fps), x$n_frames / x$fps, length(x$masks)))
  figure <- switch(x$figure_motion,
                   static = "figure static",
                   opposite = sprintf("figure field scrolls right (%d lap(s))", x$figure_laps),
                   travel = sprintf("figure travels right (%d crossing(s))", x$figure_laps))
  cat(sprintf("  %d background lap(s), %s; %d sticks\n", x$laps, figure, nrow(x$sticks)))
  cat(sprintf("  loop period %d frames, rendered once and repeated %d time(s)\n",
              x$period, x$n_frames %/% x$period))
  invisible(x)
}

#' Loop period of a clip (pure)
#'
#' A field making `laps` whole laps over the clip repeats every
#' `n_frames / gcd(n_frames, laps)` frames (every frame if it does not move).
#' An animation of `n_masks` frames played at `mask_fps / fps = a / b` (lowest
#' terms) repeats every `b * n_masks / gcd(a, n_masks)` frames; a single mask
#' has period 1. The clip repeats with the least common multiple of the
#' background, figure field and animation periods.
#'
#' @param n_frames Frames in the clip.
#' @param laps Whole background laps over the clip.
#' @param n_masks Number of mask frames.
#' @param mask_fps,fps Mask playback rate and output frame rate.
#' @param figure_laps Whole laps of the figure field over the clip (0 if it
#'   does not move).
#' @return List with `background`, `figure`, `mask`, `period` (frames) and
#'   `mask_ratio` (integer `c(a, b)`).
#' @examples
#' loop_period(720, laps = 4, n_masks = 1, mask_fps = 30, fps = 60)$period   # 180
#' loop_period(720, laps = 4, n_masks = 12, mask_fps = 30, fps = 60)$period  # 360
#' loop_period(720, laps = 4, n_masks = 1, mask_fps = 30, fps = 60,
#'             figure_laps = 3)$period                                        # 720
#' @export
loop_period <- function(n_frames, laps, n_masks, mask_fps, fps, figure_laps = 0L) {
  ratio <- as_fraction(mask_fps / fps)
  p_bg <- n_frames %/% gcd(n_frames, laps)
  p_fig <- n_frames %/% gcd(n_frames, figure_laps)
  p_mask <- if (n_masks == 1L) 1L else ratio[2] * n_masks %/% gcd(ratio[1], n_masks)
  list(background = as.integer(p_bg), figure = as.integer(p_fig), mask = as.integer(p_mask),
       period = as.integer(lcm(lcm(p_bg, p_fig), p_mask)), mask_ratio = ratio)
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
  n <- scene$n_frames
  mi <- (f * scene$mask_ratio[1]) %/% scene$mask_ratio[2] %% length(scene$masks) + 1L
  mask <- scene$masks[[mi]]
  dx <- figure_offset(scene, f)   # where a travelling figure is; 0 otherwise

  bgi <- which(!s$figure)
  fgi <- which(s$figure)
  x <- s$x - scene$margin
  y <- s$y - scene$margin
  x[bgi] <- (s$x[bgi] - lap_shift(scene$laps, f, n, scene$field_w)) %% scene$field_w - scene$margin
  keep <- logical(nrow(s))
  keep[bgi] <- !in_mask(mask, x[bgi] - dx, y[bgi])
  if (scene$figure_motion == "opposite") {
    x[fgi] <- (s$x[fgi] + lap_shift(scene$figure_laps, f, n, scene$field_w)) %% scene$field_w -
      scene$margin
    keep[fgi] <- in_mask(mask, x[fgi], y[fgi])
  } else {
    x[fgi] <- x[fgi] + dx
    keep[fgi] <- scene$fg_keep[[mi]]
  }
  data.frame(x0 = (x - s$hx)[keep], y0 = (y - s$hy)[keep],
             x1 = (x + s$hx)[keep], y1 = (y + s$hy)[keep],
             col = s$col[keep], lwd = s$lwd[keep])
}

# Exact distance a field making `laps` laps of width `w` over `n` frames has moved by frame f
lap_shift <- function(laps, f, n, w) ((laps * f) %% n) * w / n

# Horizontal offset of a travelling figure from its fitted position, in
# [-travel_w / 2, travel_w / 2): it starts centred and wraps while off screen
figure_offset <- function(scene, f) {
  if (scene$figure_motion != "travel") return(0)
  w <- scene$travel_w
  (lap_shift(scene$figure_laps, f, scene$n_frames, w) + w / 2) %% w - w / 2
}

whole_laps <- function(speed, seconds, lap_w) {
  if (speed == 0) return(0L)
  max(1L, as.integer(round(speed * seconds / lap_w)))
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

check_speeds <- function(speed, figure_speed, figure_motion) {
  ok <- function(v) is.numeric(v) && length(v) == 1L && is.finite(v) && v >= 0
  if (!ok(speed)) stop("`speed` must be a single number >= 0.", call. = FALSE)
  if (figure_motion == "static" && speed == 0) {
    stop("`speed = 0` needs a moving figure field: figure_motion = \"opposite\" or \"travel\".", call. = FALSE)
  }
  if (figure_motion != "static" && !(ok(figure_speed) && figure_speed > 0)) {
    stop("`figure_speed` must be a single positive number.", call. = FALSE)
  }
}

check_morph <- function(morph) {
  if (!is.numeric(morph) || length(morph) != 1L || !is.finite(morph) || morph < 1 || morph %% 1 != 0) {
    stop("`morph` must be a single whole number >= 1.", call. = FALSE)
  }
  as.integer(morph)
}

check_positive <- function(...) {
  args <- list(...)
  nm <- vapply(substitute(list(...))[-1], deparse, "")
  bad <- !vapply(args, function(v) is.numeric(v) && length(v) == 1L && is.finite(v) && v > 0, TRUE)
  if (any(bad)) stop(sprintf("`%s` must be a single positive number.", nm[bad][1]), call. = FALSE)
}
