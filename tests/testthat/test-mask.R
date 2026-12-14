rgba_of <- function(r, g, b, a) {
  dims <- dim(r)
  array(c(r, g, b, a), dim = c(dims, 4))
}

test_that("alpha channel defines the figure when the image has transparency", {
  a <- matrix(c(0, 1, 0.2, 0.9), 2, 2)
  ones <- matrix(1, 2, 2)
  m <- mask_from_rgba(rgba_of(ones, ones, ones, a))
  expect_equal(m, a > 0.5)
})

test_that("luminance defines the figure for opaque images; invert flips it", {
  lum <- matrix(c(0, 1, 0.3, 0.8), 2, 2)
  rgba <- rgba_of(lum, lum, lum, matrix(1, 2, 2))
  expect_equal(mask_from_rgba(rgba), lum < 0.5)
  expect_equal(mask_from_rgba(rgba, invert = TRUE), !(lum < 0.5))
  expect_error(mask_from_rgba(rgba, threshold = 1), "threshold")
})

test_that("fit_masks centres the union box and scales it to the canvas", {
  m <- matrix(FALSE, 20, 40)
  m[6:10, 11:30] <- TRUE                     # 5 x 20 box
  out <- fit_masks(list(m), width = 100, height = 50, scale = 0.8)[[1]]
  expect_equal(dim(out), c(50, 100))
  rows <- range(which(rowSums(out) > 0))
  cols <- range(which(colSums(out) > 0))
  expect_equal(diff(cols) + 1, 80)           # width limits: 0.8 * 100
  expect_equal(diff(rows) + 1, 20)           # aspect kept: 80 / 4
  expect_equal(sum(out), 80 * 20)
  expect_lte(abs(mean(cols) - 50.5), 1)
  expect_lte(abs(mean(rows) - 25.5), 1)
})

test_that("fit_masks keeps frames aligned to their common box", {
  a <- matrix(FALSE, 10, 10); a[2:3, 2:3] <- TRUE
  b <- matrix(FALSE, 10, 10); b[8:9, 8:9] <- TRUE
  out <- fit_masks(list(a, b), 16, 16, scale = 1)
  expect_true(out[[1]][1, 1] && out[[2]][16, 16])
  expect_false(out[[1]][16, 16] || out[[2]][1, 1])
  expect_error(fit_masks(list(matrix(FALSE, 3, 3)), 10, 10), "empty")
})

test_that("read_masks reads PNG alpha, multi-frame GIF and folders", {
  tmp <- withr_local_dir()
  # transparent canvas, opaque black box at rows 6:15, cols 11:30
  arr <- array(0, c(20, 40, 4)); arr[6:15, 11:30, 4] <- 1
  png <- file.path(tmp, "a.png")
  magick::image_write(magick::image_read(arr), png, format = "png")
  m <- read_masks(png)
  expect_length(m, 1L)
  expect_equal(dim(m[[1]]), c(20, 40))
  expect_equal(which(m[[1]]), which(arr[, , 4] > 0.5))

  opaque <- function(rows, cols) {
    a <- array(1, c(20, 40, 3)); a[rows, cols, ] <- 0
    magick::image_read(a)
  }
  frames <- c(opaque(6:15, 11:30), opaque(2:5, 30:38))
  gif <- file.path(tmp, "a.gif")
  magick::image_write(magick::image_animate(frames, fps = 10, optimize = TRUE), gif)
  g <- read_masks(gif)
  expect_length(g, 2L)
  expect_equal(sum(g[[2]]), 4 * 9)        # coalesced: frame 2 is complete, not a delta

  dir.create(file.path(tmp, "frames"))
  magick::image_write(frames[1], file.path(tmp, "frames", "f1.png"))
  magick::image_write(frames[2], file.path(tmp, "frames", "f2.png"))
  expect_equal(read_masks(file.path(tmp, "frames")), g)

  expect_error(read_masks(file.path(tmp, "missing.png")), "does not exist")
  blank <- file.path(tmp, "blank.png")
  magick::image_write(magick::image_blank(10, 10, "white"), blank)
  expect_error(read_masks(blank), "empty figure mask")
})
