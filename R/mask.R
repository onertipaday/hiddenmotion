#' Read silhouette mask(s) from an image, animated GIF or folder of frames
#'
#' The figure is taken from the alpha channel when the image has any
#' transparency, otherwise from luminance (dark figure on light background).
#'
#' @param path A PNG/JPEG/GIF file (multi-frame GIFs give one mask per frame)
#'   or a directory of PNG/JPEG frames, read in file-name order.
#' @param threshold Value in (0, 1). Alpha above it, or luminance below it,
#'   counts as figure.
#' @param invert If `TRUE`, swap figure and background (e.g. white figure on
#'   black background).
#' @return A list of logical matrices (rows = y, columns = x), one per frame.
#' @examples
#' masks <- read_masks(hm_example("runner"))
#' length(masks)
#' dim(masks[[1]])
#' # plot the first frame (black = figure)
#' m <- masks[[1]]
#' image(t(m)[, nrow(m):1], col = c("white", "black"), axes = FALSE)
#' @export
read_masks <- function(path, threshold = 0.5, invert = FALSE) {
  check_threshold(threshold)
  imgs <- read_images(path)
  masks <- lapply(seq_along(imgs), function(i) {
    m <- mask_from_rgba(rgba_array(imgs[[i]]), threshold, invert)
    if (!any(m)) stop(sprintf("Frame %d of '%s' has an empty figure mask; check `threshold`/`invert`.", i, path), call. = FALSE)
    if (all(m)) stop(sprintf("Frame %d of '%s' is all figure; check `threshold`/`invert`.", i, path), call. = FALSE)
    m
  })
  sizes <- unique(lapply(masks, dim))
  if (length(sizes) != 1L) stop(sprintf("Frames of '%s' differ in size.", path), call. = FALSE)
  masks
}

read_images <- function(path) {
  if (!file.exists(path)) stop(sprintf("Input '%s' does not exist.", path), call. = FALSE)
  if (dir.exists(path)) {
    files <- sort(list.files(path, pattern = "\\.(png|jpe?g)$", ignore.case = TRUE, full.names = TRUE))
    if (length(files) == 0L) stop(sprintf("No PNG/JPEG frames in directory '%s'.", path), call. = FALSE)
    return(lapply(files, magick::image_read))
  }
  img <- magick::image_coalesce(magick::image_read(path))  # GIF frames as full images
  lapply(seq_along(img), function(i) img[i])
}

rgba_array <- function(img) {
  # magick gives raw [channel, width, height]; return numeric [height, width, 4] in [0, 1].
  # unclass() first: magick's as.integer() method for bitmaps already transposes.
  raw <- magick::image_data(img, channels = "rgba")
  a <- array(as.integer(unclass(raw)), dim = dim(raw)) / 255
  aperm(a, c(3, 2, 1))
}

#' Figure mask from an RGBA array (pure)
#'
#' @param rgba Numeric array `[height, width, 4]` with values in `[0, 1]`.
#' @inheritParams read_masks
#' @return Logical matrix `[height, width]`, `TRUE` = figure.
#' @examples
#' # 2 x 2 image: one opaque pixel on a transparent background
#' rgba <- array(1, c(2, 2, 4)); rgba[, , 4] <- c(1, 0, 0, 0)
#' mask_from_rgba(rgba)
#' @export
mask_from_rgba <- function(rgba, threshold = 0.5, invert = FALSE) {
  stopifnot(length(dim(rgba)) == 3L, dim(rgba)[3] == 4L)
  check_threshold(threshold)
  alpha <- rgba[, , 4]
  m <- if (any(alpha < 1)) {
    alpha > threshold
  } else {
    lum <- 0.2126 * rgba[, , 1] + 0.7152 * rgba[, , 2] + 0.0722 * rgba[, , 3]
    lum < threshold
  }
  if (invert) !m else m
}

#' Place masks on the output canvas (pure)
#'
#' Crops all frames to the bounding box of their union, scales them with
#' nearest-neighbour sampling so that box fills `scale` of the canvas in its
#' limiting dimension, and centres it.
#'
#' @param masks List of logical matrices of equal size.
#' @param width,height Canvas size in pixels.
#' @param scale Fraction of the canvas the figure may occupy, in (0, 1].
#' @return List of logical matrices `[height, width]`.
#' @examples
#' m <- matrix(FALSE, 20, 40); m[6:10, 11:30] <- TRUE
#' fitted <- fit_masks(list(m), width = 100, height = 100, scale = 0.8)[[1]]
#' range(which(colSums(fitted) > 0))   # 80 px wide, centred
#' @export
fit_masks <- function(masks, width, height, scale = 0.8) {
  stopifnot(is.list(masks), length(masks) > 0L, scale > 0, scale <= 1)
  union <- Reduce(`|`, masks)
  if (!any(union)) stop("All masks are empty.", call. = FALSE)
  rows <- range(which(rowSums(union) > 0))
  cols <- range(which(colSums(union) > 0))
  bh <- diff(rows) + 1
  bw <- diff(cols) + 1
  k <- scale * min(width / bw, height / bh)
  nw <- max(1L, round(bw * k))
  nh <- max(1L, round(bh * k))
  # nearest-neighbour source indices for each target pixel of the box
  src_r <- rows[1] + pmin(bh - 1, floor((seq_len(nh) - 0.5) / k))
  src_c <- cols[1] + pmin(bw - 1, floor((seq_len(nw) - 0.5) / k))
  top <- (height - nh) %/% 2
  left <- (width - nw) %/% 2
  lapply(masks, function(m) {
    out <- matrix(FALSE, height, width)
    out[top + seq_len(nh), left + seq_len(nw)] <- m[src_r, src_c]
    out
  })
}

check_threshold <- function(threshold) {
  if (!is.numeric(threshold) || length(threshold) != 1L || threshold <= 0 || threshold >= 1) {
    stop("`threshold` must be a single number in (0, 1).", call. = FALSE)
  }
}
