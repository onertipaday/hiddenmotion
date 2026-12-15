#' Smooth in-between silhouettes (pure)
#'
#' Inserts `k - 1` interpolated masks between consecutive frames of a looping
#' sequence (the last frame leads back to the first) by blending the frames'
#' signed distance fields. The original frames are kept unchanged.
#'
#' The signed distances are exact on a grid of at most `grid` pixels on the
#' long side and are interpolated bilinearly to full size, which also smooths
#' the outlines of the new frames. They are clipped at `clamp` pixels, so
#' outlines that move less than about `2 * clamp` between two frames slide
#' smoothly, while a part that moves further (a swinging leg in a short
#' sequence) stays whole and switches position halfway instead of thinning
#' out; ties go to the nearer original frame.
#'
#' @param masks List of logical matrices of equal size, e.g. from
#'   [read_masks()] or [fit_masks()].
#' @param k Frames per original frame; `1` returns `masks` unchanged.
#' @param clamp Distance clip in pixels. The default, 2.5% of the short side
#'   of the figure's bounding box, is about half a limb's width for the
#'   bundled examples.
#' @param grid Long side, in pixels, of the grid the distances are computed on.
#' @return List of `length(masks) * k` logical matrices (just `masks` for a
#'   single mask).
#' @examples
#' runner <- read_masks(hm_example("runner"))
#' smooth <- morph_masks(runner, k = 3)
#' length(smooth)   # 6 frames become 18
#' identical(smooth[[4]], runner[[2]])   # originals are kept
#' @export
morph_masks <- function(masks, k = 2L, clamp = NULL, grid = 256L) {
  stopifnot(is.list(masks), length(masks) >= 1L)
  k <- check_morph(k)
  if (k == 1L || length(masks) == 1L) return(masks)
  d <- dim(masks[[1]])
  if (!all(vapply(masks, function(m) identical(dim(m), d), TRUE))) {
    stop("All masks must have the same size.", call. = FALSE)
  }
  if (min(d) < 2L) stop("Masks must be at least 2 x 2 pixels.", call. = FALSE)
  step <- max(1L, min(ceiling(max(d) / grid), min(d) %/% 2L))
  rows <- coarse_positions(d[1], step)
  cols <- coarse_positions(d[2], step)
  if (is.null(clamp)) clamp <- 0.025 * min(bbox_size(masks))
  stopifnot(is.numeric(clamp), length(clamp) == 1L, clamp > 0)
  cl <- clamp / step                                   # in grid pixels
  sdf <- lapply(masks, function(m) {
    s <- signed_distance(m[rows, cols, drop = FALSE])
    s[] <- pmax(-cl, pmin(cl, s))
    s
  })
  up_r <- interp_matrix(d[1], rows)
  up_c <- t(interp_matrix(d[2], cols))
  tol <- 1e-9
  nxt <- c(seq_along(masks)[-1], 1L)
  unlist(lapply(seq_along(masks), function(i) {
    between <- lapply(seq_len(k - 1L) / k, function(w) {
      s <- up_r %*% ((1 - w) * sdf[[i]] + w * sdf[[nxt[i]]]) %*% up_c
      # parts of the nearer frame lying wholly outside the other one stay whole
      first <- w <= 0.5
      near <- if (first) masks[[i]] else masks[[nxt[i]]]
      other <- up_r %*% (if (first) sdf[[nxt[i]]] else sdf[[i]]) %*% up_c
      s > tol | (near & (abs(s) <= tol | other <= tol - cl))
    })
    c(masks[i], between)
  }), recursive = FALSE)
}

# Height and width of the bounding box of all masks together
bbox_size <- function(masks) {
  u <- Reduce(`|`, masks)
  c(diff(range(which(rowSums(u) > 0))), diff(range(which(colSums(u) > 0)))) + 1
}

# Sample positions (1-based) every `step` pixels, centred in each block
coarse_positions <- function(n, step) {
  unique(pmin(n, seq(1L + (step - 1L) %/% 2L, n, by = step)))
}

# n x length(pos) matrix of linear interpolation weights from the samples at
# `pos` to every index 1..n (constant beyond the first and last sample)
interp_matrix <- function(n, pos) {
  r <- seq_len(n)
  if (length(pos) == 1L) return(matrix(1, n, 1L))
  j <- findInterval(r, pos, all.inside = TRUE)
  w <- pmin(1, pmax(0, (r - pos[j]) / (pos[j + 1L] - pos[j])))
  m <- matrix(0, n, length(pos))
  m[cbind(r, j)] <- 1 - w
  m[cbind(r, j + 1L)] <- m[cbind(r, j + 1L)] + w
  m
}

# Positive inside the mask, negative outside, in grid pixels
signed_distance <- function(m) edt(!m) - edt(m)

# Exact Euclidean distance from every pixel to the nearest TRUE pixel
# (separable: distances along columns, then an exact minimum along rows).
edt <- function(feature) {
  h <- nrow(feature)
  w <- ncol(feature)
  if (!any(feature)) return(matrix(Inf, h, w))
  i <- row(feature)
  idx <- ifelse(feature, i, NA_integer_)
  above <- apply(idx, 2L, function(v) cummax(ifelse(is.na(v), -Inf, v)))
  below <- apply(idx, 2L, function(v) rev(cummin(rev(ifelse(is.na(v), Inf, v)))))
  g2 <- matrix(pmin(i - above, below - i)^2, h, w)
  dk <- outer(seq_len(w), seq_len(w), function(a, b) (a - b)^2)   # [source col, target col]
  d2 <- t(vapply(seq_len(h), function(r) {
    cand <- dk + g2[r, ]                    # cand[k, j] = (j - k)^2 + g(r, k)^2
    cand[cbind(max.col(-t(cand), ties.method = "first"), seq_len(w))]
  }, numeric(w)))
  sqrt(d2)
}
