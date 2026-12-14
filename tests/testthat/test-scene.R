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
