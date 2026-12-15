#' Render a motion-defined hidden-figure video from a silhouette
#'
#' One call from silhouette to video: reads the masks, builds the scene with
#' [hm_scene()] and renders it with [hm_render()]. The figure is visible only
#' while the video plays: background sticks scroll, figure sticks stay put,
#' and a paused frame is uniform noise.
#'
#' A single image gives a still figure; an animated GIF or a folder of frames
#' gives a moving figure, played at `mask_fps`.
#'
#' @param input Silhouette image, animated GIF, folder of frames (see
#'   [read_masks()]), or a list of logical masks.
#' @param output Output file ending in `.mp4` or `.gif`.
#' @param ... Scene settings passed to [hm_scene()]: `width`, `height`, `fps`,
#'   `duration`, `speed`, `figure_motion`, `figure_speed`, `figure_scale`,
#'   `mask_fps`, `morph`, `density`, `stick_length`, `stick_widths`,
#'   `palette`, `seed`, `seamless`.
#' @param threshold,invert Passed to [read_masks()].
#' @inheritParams hm_render
#' @return `output`, invisibly.
#' @examples
#' \donttest{
#' # still figure: one frame of the Muybridge cat
#' cat_frame <- read_masks(hm_example("cat"))[1]
#' out <- hidden_motion(cat_frame, tempfile(fileext = ".mp4"), width = 270,
#'                      height = 270, fps = 30, duration = 2, workers = 1)
#'
#' # moving figure: the galloping cat sequence
#' hidden_motion(hm_example("cat"), tempfile(fileext = ".gif"), width = 270,
#'               height = 270, fps = 30, duration = 2, mask_fps = 45,
#'               workers = 1)
#' }
#' \dontrun{
#' # full-size video, all defaults (parallel, GPU encoder when available)
#' hidden_motion(hm_example("runner"), "runner.mp4", mask_fps = 15)
#' }
#' @export
hidden_motion <- function(input, output, ..., threshold = 0.5, invert = FALSE,
                          workers = hm_default_workers(), encoder = "auto",
                          quality = NULL, tmpdir = tempdir(), verbose = interactive()) {
  masks <- if (is.list(input)) input else read_masks(input, threshold, invert)
  scene <- hm_scene(masks, ...)
  hm_render(scene, output, workers = workers, encoder = encoder,
            quality = quality, tmpdir = tmpdir, verbose = verbose)
}

#' Render one frame of a scene
#'
#' Useful to inspect a scene before rendering the whole clip: any single
#' frame should show no trace of the figure.
#'
#' @param scene An [hm_scene()].
#' @param f Frame index, from 0.
#' @return A `raster` (plot it with `plot()`).
#' @examples
#' sc <- hm_scene(read_masks(hm_example("cat")), width = 240, height = 240,
#'                fps = 30, duration = 2, mask_fps = 45)
#' plot(hm_frame(sc, 0))
#' @export
hm_frame <- function(scene, f = 0) {
  stopifnot(inherits(scene, "hm_scene"))
  cap <- open_capture(scene$width, scene$height)
  on.exit(grDevices::dev.off(cap$dev), add = TRUE)
  draw_segments(frame_segments(scene, f), scene$width, scene$height)
  grDevices::as.raster(cap$capture(native = FALSE))
}

#' Render a scene to MP4 or GIF
#'
#' Renders the scene's unique frames (one loop period) in parallel worker
#' processes, encodes the period once and repeats it losslessly to the full
#' duration.
#'
#' The unique frames are written uncompressed to `tmpdir` first:
#' `period x width x height x 4` bytes (about 1.7 GB for the default 1080 px
#' clip), twice that for GIF. Rendering stops before drawing anything if
#' `tmpdir` has less free space than that.
#'
#' @param scene An [hm_scene()].
#' @param output Output file ending in `.mp4` or `.gif`.
#' @param workers Number of R worker processes for drawing; 1 renders in this
#'   session. Capped so each worker gets at least 4 frames.
#' @param encoder MP4 encoder: `"auto"` (the first GPU encoder ffmpeg can use
#'   among `h264_nvenc`, `h264_qsv`, `h264_vaapi` and `h264_videotoolbox`,
#'   else `libx264` on the CPU) or one of the names in [hm_encoders()].
#'   Ignored for GIF.
#' @param quality Encoder quality: x264 CRF or the hardware encoder's
#'   quantiser (lower is better and larger), or VideoToolbox's `-q:v`
#'   (higher is better). `NULL` uses the encoder's default (see
#'   [hm_encoders()]).
#' @param tmpdir Folder for the temporary frames; choose one on a disk with
#'   enough free space for large clips.
#' @param verbose Print progress messages.
#' @return `output`, invisibly.
#' @examples
#' \donttest{
#' sc <- hm_scene(read_masks(hm_example("runner")), width = 270, height = 270,
#'                fps = 30, duration = 2, mask_fps = 15)
#' hm_render(sc, tempfile(fileext = ".mp4"), workers = 2)
#' }
#' @export
hm_render <- function(scene, output, workers = hm_default_workers(), encoder = "auto",
                      quality = NULL, tmpdir = tempdir(), verbose = interactive()) {
  stopifnot(inherits(scene, "hm_scene"))
  fmt <- output_format(output)
  check_output(fmt, scene)
  if (encoder != "auto") encoder_args(encoder, 0)   # unknown names fail before rendering
  check_space(tmpdir, temp_bytes(scene, fmt))
  say <- function(...) if (verbose) message(sprintf(...))

  tmp <- tempfile("hiddenmotion_", tmpdir = tmpdir)
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  t0 <- Sys.time()
  chunks <- render_period(scene, tmp, workers, say)
  say("Rendered %d unique frames in %.1f s.", scene$period, as.numeric(Sys.time() - t0, units = "secs"))

  t1 <- Sys.time()
  if (fmt == "mp4") {
    enc <- resolve_encoder(encoder, scene$width, scene$height, say)
    write_mp4(chunks, scene, output, enc, quality, tmp, say)
  } else {
    write_gif(chunks, scene, output, tmp)
  }
  say("Encoded %s in %.1f s.", basename(output), as.numeric(Sys.time() - t1, units = "secs"))
  invisible(output)
}

#' Default number of worker processes
#'
#' Half the logical cores minus one, at most 8. Drawing is memory-bound:
#' on the reference laptop (Intel i7-12700H, 6 performance + 8 efficiency
#' cores) the speed-up flattens at about 3x from 6 workers on
#' (`data-raw/benchmark.R`, table in the vignette). `parallel::detectCores(logical = FALSE)` is not
#' used because it misreports hybrid CPUs. Under `R CMD check` with
#' `_R_CHECK_LIMIT_CORES_` set, at most 2.
#'
#' @return Integer.
#' @examples
#' hm_default_workers()
#' @export
hm_default_workers <- function() {
  n <- parallel::detectCores(logical = TRUE)
  if (is.na(n)) return(1L)
  cap <- if (tolower(Sys.getenv("_R_CHECK_LIMIT_CORES_", "false")) %in% c("", "false")) 8L else 2L
  as.integer(max(1L, min(cap, n %/% 2L - 1L)))
}

# ---- rendering internals ------------------------------------------------------
open_capture <- function(width, height) {
  # units = "px" with res = 96 makes lwd = 1 exactly one pixel
  capture <- ragg::agg_capture(width = width, height = height, units = "px",
                               res = 96, background = "black")
  graphics::par(mar = c(0, 0, 0, 0))
  list(capture = capture, dev = grDevices::dev.cur())
}

draw_segments <- function(segs, width, height) {
  graphics::plot.new()
  graphics::plot.window(xlim = c(0, width), ylim = c(height, 0), xaxs = "i", yaxs = "i")
  graphics::segments(segs$x0, segs$y0, segs$x1, segs$y1,
                     col = segs$col, lwd = segs$lwd, lend = "round")
}

# Draw frames and append them as raw RGBA to `path` (one file per chunk).
render_chunk <- function(scene, frames, path) {
  cap <- open_capture(scene$width, scene$height)
  on.exit(grDevices::dev.off(cap$dev), add = TRUE)
  con <- file(path, "wb")
  on.exit(close(con), add = TRUE, after = FALSE)
  for (f in frames) {
    draw_segments(frame_segments(scene, f), scene$width, scene$height)
    # nativeRaster: row-major packed RGBA, little-endian bytes R, G, B, A
    writeBin(as.vector(cap$capture(native = TRUE)), con, size = 4L, endian = "little")
  }
  path
}

# k contiguous, near-equal chunks of frames 0..n-1
split_frames <- function(n, k) {
  k <- max(1L, min(as.integer(k), as.integer(n)))
  f <- seq_len(n) - 1L
  unname(split(f, (f * k) %/% n))
}

render_period <- function(scene, dir, workers, say) {
  workers <- max(1L, min(as.integer(workers), scene$period %/% 4L))
  frames <- split_frames(scene$period, workers)
  paths <- file.path(dir, sprintf("chunk_%03d.rgba", seq_along(frames)))
  if (workers == 1L) {
    say("Rendering %d frames in this session...", scene$period)
    return(mapply(render_chunk, frames = frames, path = paths,
                  MoreArgs = list(scene = scene), USE.NAMES = FALSE))
  }
  say("Rendering %d frames on %d workers...", scene$period, workers)
  cl <- start_workers(workers)
  on.exit(parallel::stopCluster(cl), add = TRUE)
  # ship the scene once per worker (masks as bits: 32x smaller). Functions
  # defined here carry the package namespace, so workers load hiddenmotion.
  parallel::clusterCall(cl, worker_init, pack_scene(scene))
  unlist(parallel::clusterMap(cl, worker_render, frames, paths, .scheduling = "static"))
}

# Worker processes that see the same libraries as this session: a package
# found only through .libPaths() here (as in R CMD build's temporary library)
# would otherwise be missing on the workers when they load the namespace.
start_workers <- function(n) {
  cl <- parallel::makePSOCKcluster(n)
  # evaluated on the worker: .libPaths itself would travel as a copy of this
  # session's closure and set only that copy's paths
  parallel::clusterCall(cl, eval, call(".libPaths", .libPaths()))
  cl
}

worker_init <- function(packed) {
  assign("worker_scene", unpack_scene(packed), envir = .hm_cache)
  NULL
}

worker_render <- function(frames, path) {
  render_chunk(.hm_cache$worker_scene, frames, path)
}

pack_scene <- function(scene) {
  dims <- lapply(scene$masks, dim)
  # packBits needs a multiple of 8 bits: pad, and trim again in unpack_scene()
  scene$masks <- lapply(scene$masks, function(m) packBits(c(as.vector(m), logical((-length(m)) %% 8L))))
  scene$mask_dims <- dims
  scene
}

unpack_scene <- function(packed) {
  packed$masks <- Map(function(bits, d) {
    matrix(as.logical(rawToBits(bits))[seq_len(prod(d))], d[1], d[2])
  }, packed$masks, packed$mask_dims)
  packed$mask_dims <- NULL
  packed
}

output_format <- function(output) {
  ext <- tolower(tools::file_ext(output))
  if (!ext %in% c("mp4", "gif")) stop(sprintf("`output` '%s' must end in .mp4 or .gif.", output), call. = FALSE)
  ext
}

# Temporary bytes: the raw frames, plus PNG copies for GIF (bounded by the raw size)
temp_bytes <- function(scene, fmt) {
  raw <- as.numeric(scene$period) * scene$width * scene$height * 4
  if (fmt == "gif") 2 * raw else raw
}

free_bytes <- function(dir) ps::ps_disk_usage(dir)$available

check_space <- function(dir, need) {
  if (!dir.exists(dir)) stop(sprintf("`tmpdir` '%s' does not exist.", dir), call. = FALSE)
  free <- free_bytes(dir)
  if (free < need) {
    stop(sprintf(paste0("Rendering needs about %.2f GB of temporary space in '%s', but only %.2f GB ",
                        "are free. Set `tmpdir` to a folder on a larger disk, or shorten the loop ",
                        "period (smaller size, or a duration with fewer unique frames)."),
                 need / 1e9, dir, free / 1e9), call. = FALSE)
  }
}

check_output <- function(fmt, scene) {
  if (fmt == "mp4" && (scene$width %% 2L != 0L || scene$height %% 2L != 0L)) {
    stop("MP4 output needs even `width` and `height`.", call. = FALSE)
  }
  if (!nzchar(Sys.which("ffmpeg"))) {
    stop("`ffmpeg` is needed on the PATH to assemble the video.", call. = FALSE)
  }
  if (fmt == "gif" && scene$fps > 50) {
    stop("GIF frame delays below 2/100 s play slowly in most viewers: use `fps` <= 50 (e.g. 30).", call. = FALSE)
  }
}
