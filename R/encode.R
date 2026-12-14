#' Video encoders and their availability
#'
#' Lists the MP4 encoders `hm_render()` can use, whether the local ffmpeg can
#' actually open each one (a short test encode, cached for the session), and
#' its default quality value.
#'
#' Default qualities give the same fidelity on stick-noise frames (SSIM
#' about 0.90 against the uncompressed frames; the ceiling set by 4:2:0
#' chroma subsampling is about 0.92). At that fidelity `h264_nvenc` files are
#' about 1.6 times larger than `libx264` ones and `hevc_nvenc` files about
#' 0.74 times (`data-raw/encoder_quality.R`; table in the vignette).
#' `"auto"` prefers `h264_nvenc` because H.264 plays everywhere; choose
#' `encoder = "hevc_nvenc"` for smaller files.
#'
#' @param width,height Frame size to probe with.
#' @return Data frame `encoder`, `device`, `available`, `default_quality`.
#' @examples
#' \donttest{
#' if (nzchar(Sys.which("ffmpeg"))) hm_encoders()
#' }
#' @export
hm_encoders <- function(width = 1080, height = 1080) {
  enc <- encoder_table()
  enc$available <- vapply(enc$encoder, probe_encoder, TRUE, width = width, height = height)
  enc
}

encoder_table <- function() {
  data.frame(
    encoder = c("h264_nvenc", "hevc_nvenc", "libx264"),
    device = c("NVIDIA GPU", "NVIDIA GPU", "CPU"),
    default_quality = c(21, 24, 16)
  )
}

encoder_args <- function(encoder, quality) {
  switch(encoder,
    libx264 = c("-c:v", "libx264", "-preset", "medium", "-crf", quality),
    # constant QP: in VBR mode NVENC caps the bitrate on noise and ignores -cq
    h264_nvenc = c("-c:v", "h264_nvenc", "-preset", "p5", "-rc", "constqp", "-qp", quality),
    hevc_nvenc = c("-c:v", "hevc_nvenc", "-preset", "p5", "-rc", "constqp", "-qp", quality,
                   "-tag:v", "hvc1"),
    stop(sprintf("Unknown encoder '%s'; see hm_encoders().", encoder), call. = FALSE)
  )
}

# RGB -> BT.709 limited range, converted explicitly and tagged to match
colour_args <- function() {
  c("-vf", "scale=out_color_matrix=bt709:out_range=tv,format=yuv420p",
    "-colorspace", "bt709", "-color_primaries", "bt709", "-color_trc", "bt709",
    "-color_range", "tv")
}

# Session cache for probe results (mutable on purpose: probing costs ~0.5 s)
.hm_cache <- new.env(parent = emptyenv())

probe_encoder <- function(encoder, width, height) {
  key <- sprintf("%s_%dx%d", encoder, as.integer(width), as.integer(height))
  if (!is.null(.hm_cache[[key]])) return(.hm_cache[[key]])
  q <- encoder_table()$default_quality[encoder_table()$encoder == encoder]
  args <- c("-hide_banner", "-loglevel", "error", "-f", "lavfi",
            "-i", sprintf("color=c=black:s=%dx%d:r=30", as.integer(width), as.integer(height)),
            "-frames:v", "3", colour_args(), encoder_args(encoder, q), "-f", "null", "-")
  ok <- nzchar(Sys.which("ffmpeg")) &&
    suppressWarnings(system2("ffmpeg", args, stdout = FALSE, stderr = FALSE)) == 0L
  assign(key, ok, envir = .hm_cache)
  ok
}

resolve_encoder <- function(encoder, width, height, say) {
  if (encoder != "auto") {
    encoder_args(encoder, 0)                      # validates the name
    return(encoder)
  }
  if (probe_encoder("h264_nvenc", width, height)) {
    say("Encoding on the GPU (h264_nvenc).")
    return("h264_nvenc")
  }
  if (is.null(.hm_cache$told_no_gpu)) {
    message("No usable NVIDIA encoder (h264_nvenc) found: encoding on the CPU with libx264.")
    assign("told_no_gpu", TRUE, envir = .hm_cache)
  }
  "libx264"
}

# Stream raw RGBA chunk files, in order, into one ffmpeg process.
stream_chunks <- function(chunks, args) {
  cmd <- paste(shQuote(Sys.which("ffmpeg")), paste(shQuote(args), collapse = " "))
  con <- pipe(cmd, open = "wb")
  status <- tryCatch({
    for (path in chunks) copy_into(path, con)
    0L
  }, error = function(e) 1L)
  st <- close(con)
  if (status != 0L) return(status)
  if (is.null(st)) 0L else st
}

copy_into <- function(path, con) {
  inp <- file(path, "rb")
  on.exit(close(inp))
  repeat {
    block <- readBin(inp, "raw", 64L * 1024L^2)
    if (length(block) == 0L) break
    writeBin(block, con)
  }
}

raw_input_args <- function(scene, src = "-") {
  c("-hide_banner", "-loglevel", "error", "-y", "-f", "rawvideo", "-pix_fmt", "rgba",
    "-s", sprintf("%dx%d", scene$width, scene$height), "-r", format(scene$fps), "-i", src)
}

# Feed the raw chunk files to ffmpeg in order. On Unix ffmpeg reads them itself
# through its concat protocol (3x faster than copying through R); the protocol
# splits on "|", so paths containing it, and Windows, use the R pipe instead.
encode_chunks <- function(chunks, scene, out_args) {
  direct <- .Platform$OS.type == "unix" && !any(grepl("|", chunks, fixed = TRUE))
  if (!direct) return(stream_chunks(chunks, c(raw_input_args(scene), out_args)))
  src <- paste0("concat:", paste(chunks, collapse = "|"))
  suppressWarnings(system2("ffmpeg", shQuote(c(raw_input_args(scene, src), out_args))))
}

write_mp4 <- function(chunks, scene, output, encoder, quality, tmp, say) {
  period_file <- file.path(tmp, "period.mp4")
  encode <- function(enc) {
    q <- if (is.null(quality)) encoder_table()$default_quality[encoder_table()$encoder == enc] else quality
    encode_chunks(chunks, scene, c(colour_args(), encoder_args(enc, q), period_file))
  }
  status <- encode(encoder)
  if (status != 0L && encoder != "libx264") {
    message(sprintf("%s failed (status %s): retrying on the CPU with libx264.", encoder, status))
    status <- encode("libx264")
  }
  if (status != 0L) stop(sprintf("ffmpeg failed encoding '%s' (status %s).", output, status), call. = FALSE)
  repeat_period(period_file, scene$n_frames %/% scene$period, output, tmp)
}

# Repeat an encoded period losslessly (concat demuxer, stream copy).
repeat_period <- function(period_file, reps, output, tmp) {
  if (reps == 1L) {
    if (!file.copy(period_file, output, overwrite = TRUE)) stop(sprintf("Cannot write '%s'.", output), call. = FALSE)
    return(invisible(output))
  }
  list_file <- file.path(tmp, "repeat.txt")
  esc <- gsub("'", "'\\\\''", normalizePath(period_file))
  writeLines(rep(sprintf("file '%s'", esc), reps), list_file)
  args <- c("-hide_banner", "-loglevel", "error", "-y", "-f", "concat", "-safe", "0",
            "-i", list_file, "-c", "copy", "-movflags", "+faststart", output)
  if (system2("ffmpeg", shQuote(args)) != 0L) stop(sprintf("ffmpeg failed writing '%s'.", output), call. = FALSE)
  invisible(output)
}

write_gif <- function(chunks, scene, output, tmp) {
  png_dir <- file.path(tmp, "png")
  dir.create(png_dir)
  args <- c("-pix_fmt", "rgb24", "-start_number", "0", file.path(png_dir, "frame_%05d.png"))
  if (encode_chunks(chunks, scene, args) != 0L) stop("ffmpeg failed writing GIF frames.", call. = FALSE)
  frames <- sort(list.files(png_dir, pattern = "^frame_.*\\.png$", full.names = TRUE))
  stopifnot(length(frames) == scene$period)
  files <- rep(frames, scene$n_frames %/% scene$period)
  gifski::gifski(files, gif_file = output, width = scene$width, height = scene$height,
                 delay = 1 / scene$fps, loop = TRUE, progress = FALSE)
  invisible(output)
}
