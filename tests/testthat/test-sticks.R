field <- function(seed = 1) make_sticks(200, 100, 0.01, c(10, 20), c(2, 3), hm_palette(), seed)

test_that("make_sticks is reproducible, in range, and leaves the global RNG alone", {
  set.seed(99); before <- stats::runif(1); set.seed(99)
  s <- field()
  expect_equal(stats::runif(1), before)
  expect_identical(s, field())
  expect_false(identical(s, field(2)))
  expect_equal(nrow(s), 200)
  len <- 2 * sqrt(s$hx^2 + s$hy^2)
  expect_true(all(len >= 10 - 1e-9 & len <= 20 + 1e-9))
  expect_true(all(s$x >= 0 & s$x < 200 & s$y >= 0 & s$y < 100))
  expect_true(all(s$lwd %in% c(2, 3)))
})

test_that("stick_positions wraps within the margin band", {
  s <- field()
  p <- stick_positions(s, -1234.5, 77, margin = 10, width = 180, height = 80)
  expect_true(all(p$x >= -10 & p$x < 190 & p$y >= -10 & p$y < 90))
  p0 <- stick_positions(s, 0, 0, margin = 10, width = 180, height = 80)
  pw <- stick_positions(s, -200, 0, margin = 10, width = 180, height = 80)
  expect_equal(p0, pw)
})

