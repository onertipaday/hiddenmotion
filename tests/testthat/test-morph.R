test_that("edt is exact", {
  set.seed(3)
  f <- matrix(runif(30 * 41) < 0.05, 30, 41)
  pts <- which(f, arr.ind = TRUE)
  grid <- expand.grid(r = 1:30, c = 1:41)
  brute <- matrix(sqrt(apply(grid, 1, function(p) min((pts[, 1] - p[1])^2 + (pts[, 2] - p[2])^2))), 30, 41)
  expect_equal(hiddenmotion:::edt(f), brute)
  expect_true(all(is.infinite(hiddenmotion:::edt(matrix(FALSE, 3, 3)))))
})

disc <- function(r, n = 200) outer(1:n, 1:n, function(i, j) (i - 100.5)^2 + (j - 100.5)^2 <= r^2)

test_that("overlapping shapes slide smoothly; originals are kept", {
  out <- morph_masks(list(disc(20), disc(40)), k = 2, clamp = 100, grid = 64)
  expect_length(out, 4L)
  expect_identical(out[[1]], disc(20))
  expect_identical(out[[3]], disc(40))
  expect_equal(sqrt(sum(out[[2]]) / pi), 30, tolerance = 0.02)    # halfway radius
  expect_equal(sqrt(sum(out[[4]]) / pi), 30, tolerance = 0.02)    # and back (the loop closes)
})

test_that("a part that jumps far stays whole and switches halfway", {
  a <- matrix(FALSE, 60, 120); a[21:40, 11:30] <- TRUE
  b <- matrix(FALSE, 60, 120); b[21:40, 91:110] <- TRUE
  out <- morph_masks(list(a, b), k = 3)
  expect_identical(out[[2]], a)       # t = 1/3: still the first square, whole
  expect_identical(out[[3]], b)       # t = 2/3: already the second one, whole
})

test_that("morph_masks leaves single masks and k = 1 alone, and checks input", {
  expect_identical(morph_masks(list(disc(20)), 3), list(disc(20)))
  expect_identical(morph_masks(list(disc(20), disc(30)), 1), list(disc(20), disc(30)))
  expect_error(morph_masks(list(disc(20), disc(20, 100)), 2), "same size")
  expect_error(morph_masks(list(disc(20), disc(30)), 0), "morph")
})
