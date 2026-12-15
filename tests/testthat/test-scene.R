box_mask <- function(h = 60, w = 80) {
  m <- matrix(FALSE, h, w); m[16:45, 21:60] <- TRUE
  m
}

test_that("loop_period follows the period algebra", {
  expect_equal(loop_period(720, 4, 1, 30, 60)$period, 180L)
  expect_equal(loop_period(720, 4, 12, 30, 60)$period, 360L)      # lcm(180, 24)
  expect_equal(loop_period(720, 4, 3, 24, 60)$mask, 15L)          # ratio 2/5: 5 * 3 / gcd(2, 3)
  expect_equal(loop_period(720, 6, 1, 30, 60)$background, 120L)   # 720 / gcd(720, 6)
  expect_equal(loop_period(100, 3, 1, 10, 30)$background, 100L)   # gcd(100, 3) = 1
  expect_equal(hiddenmotion:::as_fraction(24 / 60), c(2L, 5L))
})

test_that("hm_scene enforces seamless loops unless told otherwise", {
  masks <- rep(list(box_mask()), 7)
  # 7 masks at 30/30 -> 7-frame cycle; 60 frames do not close it; 56 or 63 would
  expect_error(hm_scene(masks, width = 80, height = 80, fps = 30, duration = 2, mask_fps = 30),
               "does not close the animation cycle.*duration = 1.8666.* or 2.1 s")
  sc <- hm_scene(masks, width = 80, height = 80, fps = 30, duration = 2, mask_fps = 30, seamless = FALSE)
  expect_equal(sc$period, sc$n_frames)
  ok <- hm_scene(masks, width = 80, height = 80, fps = 30, duration = 7 / 3, mask_fps = 30)
  expect_equal(ok$n_frames %% ok$period, 0L)
})

test_that("frame_segments keeps whole sticks: figure inside, background outside", {
  sc <- hm_scene(list(box_mask()), width = 80, height = 60, fps = 30, duration = 1, figure_scale = 0.5)
  for (f in c(0, 7)) {
    segs <- frame_segments(sc, f)
    cx <- (segs$x0 + segs$x1) / 2
    cy <- (segs$y0 + segs$y1) / 2
    inside <- hiddenmotion:::in_mask(sc$masks[[1]], cx, cy)
    n_fig <- sum(sc$fg_keep[[1]])
    expect_equal(sum(inside), n_fig)
  }
  expect_identical(frame_segments(sc, 3), frame_segments(sc, 3 + sc$period))
})

test_that("a still frame has the same stick density inside and outside the figure", {
  sc <- hm_scene(list(box_mask(400, 400)), width = 400, height = 400, fps = 30, duration = 1,
                 figure_scale = 0.5, density = 0.01)
  segs <- frame_segments(sc, 11)
  cx <- (segs$x0 + segs$x1) / 2
  cy <- (segs$y0 + segs$y1) / 2
  on <- cx >= 0 & cx < 400 & cy >= 0 & cy < 400
  inside <- hiddenmotion:::in_mask(sc$masks[[1]], cx, cy)
  d_in <- sum(inside) / sum(sc$masks[[1]])
  d_out <- sum(on & !inside) / sum(!sc$masks[[1]])
  expect_lt(abs(d_in / d_out - 1), 0.08)
})

test_that("background shift is exact: the period's last frame leads into frame 0", {
  sc <- hm_scene(list(box_mask()), width = 80, height = 60, fps = 30, duration = 2)
  shift <- function(f) ((sc$laps * f) %% sc$n_frames) * sc$field_w / sc$n_frames
  expect_equal(shift(sc$period) %% sc$field_w, 0)
  expect_equal(shift(0), 0)
})

test_that("loop_period includes a moving figure field", {
  p <- loop_period(720, 4, 1, 30, 60, figure_laps = 3)
  expect_equal(p$figure, 240L)                    # 720 / gcd(720, 3)
  expect_equal(p$period, 720L)                    # lcm(180, 240)
  expect_equal(loop_period(720, 0, 1, 30, 60, figure_laps = 4)$period, 180L)   # still background
})

test_that("speeds are validated against the figure motion", {
  m <- list(box_mask())
  expect_error(hm_scene(m, width = 80, height = 60, fps = 30, duration = 1, speed = 0), "moving figure field")
  expect_error(hm_scene(m, width = 80, height = 60, fps = 30, duration = 1, speed = -1), "speed")
  expect_error(hm_scene(m, width = 80, height = 60, fps = 30, duration = 1, figure_motion = "travel",
                        figure_speed = 0), "figure_speed")
  sc <- hm_scene(m, width = 80, height = 60, fps = 30, duration = 1, figure_motion = "travel", speed = 0)
  expect_equal(sc$laps, 0L)
  expect_gte(sc$figure_laps, 1L)
})

# drawn sticks split by centre: inside the (shifted) mask or not
split_by_mask <- function(sc, f) {
  segs <- frame_segments(sc, f)
  cx <- (segs$x0 + segs$x1) / 2
  cy <- (segs$y0 + segs$y1) / 2
  mi <- (f %% sc$period * sc$mask_ratio[1]) %/% sc$mask_ratio[2] %% length(sc$masks) + 1L
  hiddenmotion:::in_mask(sc$masks[[mi]], cx - hiddenmotion:::figure_offset(sc, f), cy)
}

test_that("every figure motion keeps whole sticks, uniform density and an exact loop", {
  for (mode in c("static", "opposite", "travel")) {
    sc <- hm_scene(list(box_mask(400, 400)), width = 400, height = 400, fps = 30, duration = 2,
                   figure_scale = 0.5, density = 0.01, figure_motion = mode)
    for (f in c(0, 13, 37)) {
      segs <- frame_segments(sc, f)
      cx <- (segs$x0 + segs$x1) / 2
      cy <- (segs$y0 + segs$y1) / 2
      dx <- hiddenmotion:::figure_offset(sc, f)
      inside <- split_by_mask(sc, f)
      shifted <- hiddenmotion:::in_mask(sc$masks[[1]], seq(0.5, 399.5) - dx, rep(200, 400))
      if (any(shifted)) {
        on <- cx >= 0 & cx < 400 & cy >= 0 & cy < 400
        mask_px <- sum(hiddenmotion:::in_mask(sc$masks[[1]], rep(seq(0.5, 399.5), 400) - dx,
                                              rep(seq(0.5, 399.5), each = 400)))
        d_in <- sum(inside & on) / mask_px
        d_out <- sum(on & !inside) / (400 * 400 - mask_px)
        expect_lt(abs(d_in / d_out - 1), 0.12, label = sprintf("%s, frame %d", mode, f))
      }
    }
    expect_identical(frame_segments(sc, 5), frame_segments(sc, 5 + sc$period), label = mode)
  }
})

test_that("figure sticks move as each mode says", {
  m <- list(box_mask(200, 200))
  args <- list(m, width = 200, height = 200, fps = 30, duration = 2, figure_scale = 0.5)
  fig_centres <- function(sc, f) {
    segs <- frame_segments(sc, f)
    inside <- split_by_mask(sc, f)
    sort(((segs$x0 + segs$x1) / 2)[inside])
  }
  st <- do.call(hm_scene, args)
  expect_equal(fig_centres(st, 0), fig_centres(st, 9))           # static: same sticks, same place
  tr <- do.call(hm_scene, c(args, figure_motion = "travel", speed = 0))
  dx <- hiddenmotion:::figure_offset(tr, 9)
  expect_gt(dx, 0)
  expect_equal(fig_centres(tr, 9), fig_centres(tr, 0) + dx)      # travel: rigidly carried along
  op <- do.call(hm_scene, c(args, figure_motion = "opposite"))
  expect_false(isTRUE(all.equal(fig_centres(op, 0), fig_centres(op, 9))))   # opposite: new sticks inside
})

test_that("a travelling figure wraps only while fully off screen", {
  sc <- hm_scene(list(box_mask(200, 200)), width = 200, height = 200, fps = 30, duration = 2,
                 figure_motion = "travel")
  cols <- which(colSums(sc$masks[[1]]) > 0)
  offs <- vapply(seq_len(sc$n_frames) - 1L, function(f) hiddenmotion:::figure_offset(sc, f), 0)
  step <- sc$figure_laps * sc$travel_w / sc$n_frames
  jump <- which(diff(offs) < 0)
  expect_length(jump, sc$figure_laps)
  for (j in jump) {
    expect_gte(min(cols) - 1 + offs[j], 200 + sc$margin - step)     # gone past the right edge
    expect_lte(max(cols) + offs[j + 1], -sc$margin + step)          # comes back from the left
  }
})

test_that("morph keeps the animation cycle's duration", {
  runner <- read_masks(hm_example("runner"))
  a <- hm_scene(runner, width = 96, height = 64, fps = 60, duration = 2, mask_fps = 15)
  b <- hm_scene(runner, width = 96, height = 64, fps = 60, duration = 2, mask_fps = 15, morph = 4)
  expect_length(b$masks, 4L * length(runner))
  expect_equal(loop_period(b$n_frames, b$laps, length(b$masks), 60, 60)$mask,
               loop_period(a$n_frames, a$laps, length(a$masks), 15, 60)$mask)
  expect_equal(a$period, b$period)
  expect_error(hm_scene(runner, width = 96, height = 64, morph = 1.5), "morph")
})
