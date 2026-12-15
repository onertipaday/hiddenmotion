#' Video encoders and their availability
#'
#' Lists the MP4 encoders `hm_render()` can use, whether the local ffmpeg can
#' actually open each one (a short test encode with the real settings, cached
#' for the session), and its default quality value.
#'
#' Hardware encoders: NVIDIA NVENC, Intel Quick Sync (QSV), VA-API (Linux,
#' Intel and AMD GPUs) and Apple VideoToolbox (macOS). `"auto"` tries the
#' H.264 ones in that order and falls back to `libx264` on the CPU.
#'
#' Default qualities give the same fidelity on stick-noise frames (SSIM
#' about 0.90 against the uncompressed frames; the ceiling set by 4:2:0
#' chroma subsampling is about 0.92), measured on the reference laptop
#' (`data-raw/encoder_quality.R`; table in the vignette). At that fidelity
#' file sizes differ: HEVC encoders give the smallest files. The VideoToolbox
#' defaults are not calibrated (`calibrated = FALSE`): no Mac was available
#' to measure them.
#'
#' @param width,height Frame size to probe with.
#' @return Data frame `encoder`, `device`, `default_quality`, `calibrated`,
#'   `available`.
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
    encoder = c("h264_nvenc", "hevc_nvenc", "h264_qsv", "hevc_qsv", "h264_vaapi", "hevc_vaapi",
                "h264_videotoolbox", "hevc_videotoolbox", "libx264"),
    device = c("NVIDIA GPU", "NVIDIA GPU", "Intel GPU (Quick Sync)", "Intel GPU (Quick Sync)",
               "GPU via VA-API (Linux)", "GPU via VA-API (Linux)",
               "Apple VideoToolbox", "Apple VideoToolbox", "CPU"),
    default_quality = c(21, 24, 20, 24, 20, 24, 75, 70, 16),
    calibrated = c(rep(TRUE, 6), FALSE, FALSE, TRUE)
  )
}

# H.264 encoders tried by encoder = "auto", in order; libx264 is the fallback
auto_encoders <- c("h264_nvenc", "h264_qsv", "h264_vaapi", "h264_videotoolbox")

# Codec options: constant-quantiser modes, because rate-controlled modes cap
# the bitrate on noise and ignore the quality target (seen with NVENC VBR)
encoder_args <- function(encoder, quality) {
  switch(encoder,
    libx264 = c("-c:v", "libx264", "-preset", "medium", "-crf", quality),
    h264_nvenc = c("-c:v", "h264_nvenc", "-preset", "p5", "-rc", "constqp", "-qp", quality),
    hevc_nvenc = c("-c:v", "hevc_nvenc", "-preset", "p5", "-rc", "constqp", "-qp", quality,
                   "-tag:v", "hvc1"),
    h264_qsv = c("-c:v", "h264_qsv", "-preset", "medium", "-q:v", quality),
    hevc_qsv = c("-c:v", "hevc_qsv", "-preset", "medium", "-q:v", quality, "-tag:v", "hvc1"),
    h264_vaapi = c("-c:v", "h264_vaapi", "-rc_mode", "CQP", "-qp", quality),
    hevc_vaapi = c("-c:v", "hevc_vaapi", "-rc_mode", "CQP", "-qp", quality, "-tag:v", "hvc1"),
    # constant quality (-q:v, higher is better) needs Apple silicon
    h264_videotoolbox = c("-c:v", "h264_videotoolbox", "-q:v", quality),
    hevc_videotoolbox = c("-c:v", "hevc_videotoolbox", "-q:v", quality, "-tag:v", "hvc1"),
    stop(sprintf("Unknown encoder '%s'; see hm_encoders().", encoder), call. = FALSE)
  )
}

# Options that must precede the input: the VA-API device
encoder_input_args <- function(encoder) {
  if (!grepl("_vaapi$", encoder)) return(character())
  node <- vaapi_node()
  if (!nzchar(node)) return(character())
  c("-vaapi_device", node)
}

# RGB -> BT.709 limited range, converted explicitly and tagged to match. QSV
# and VA-API take NV12; VA-API frames are then uploaded to the GPU.
colour_args <- function(encoder = "libx264") {
  fmt <- if (grepl("_(qsv|vaapi)$", encoder)) "nv12" else "yuv420p"
  upload <- if (grepl("_vaapi$", encoder)) ",hwupload" else ""
  c("-vf", sprintf("scale=out_color_matrix=bt709:out_range=tv,format=%s%s", fmt, upload),
    "-colorspace", "bt709", "-color_primaries", "bt709", "-color_trc", "bt709",
    "-color_range", "tv")
}

# Everything after the input for one encoder
output_args <- function(encoder, quality) c(colour_args(encoder), encoder_args(encoder, quality))

default_quality <- function(encoder) {
  tab <- encoder_table()
  tab$default_quality[tab$encoder == encoder]
}

# Session cache for probe results (mutable on purpose: probing costs ~0.5 s)
.hm_cache <- new.env(parent = emptyenv())

# libva prints driver chatter to stderr; QSV and VA-API run through it
ffmpeg_env <- function() if (.Platform$OS.type == "unix") "LIBVA_MESSAGING_LEVEL=1" else character()

run_ffmpeg <- function(args, ...) {
  suppressWarnings(system2("ffmpeg", shQuote(args), env = ffmpeg_env(), ...))
}

# Encoders compiled into the local ffmpeg (cached)
ffmpeg_encoders <- function() {
  if (is.null(.hm_cache$encoders)) {
    out <- if (nzchar(Sys.which("ffmpeg"))) {
      suppressWarnings(system2("ffmpeg", c("-hide_banner", "-encoders"), stdout = TRUE, stderr = FALSE))
    } else character()
    assign("encoders", sub("^ *[A-Z.]{6} +([^ ]+).*", "\\1", out), envir = .hm_cache)
  }
  .hm_cache$encoders
}

# First render node on which ffmpeg can open a VA-API H.264 encoder (cached; "" if none)
vaapi_node <- function() {
  if (is.null(.hm_cache$vaapi_node)) {
    nodes <- sort(Sys.glob("/dev/dri/renderD*"))
    works <- function(node) {
      run_ffmpeg(c("-hide_banner", "-loglevel", "error", "-vaapi_device", node, "-f", "lavfi",
                   "-i", "color=c=black:s=64x64:r=30", "-frames:v", "1",
                   "-vf", "format=nv12,hwupload", "-c:v", "h264_vaapi", "-f", "null", "-"),
                 stdout = FALSE, stderr = FALSE) == 0L
    }
    node <- Find(works, nodes)
    assign("vaapi_node", if (is.null(node)) "" else node, envir = .hm_cache)
  }
  .hm_cache$vaapi_node
}

probe_encoder <- function(encoder, width, height) {
  key <- sprintf("%s_%dx%d", encoder, as.integer(width), as.integer(height))
  if (!is.null(.hm_cache[[key]])) return(.hm_cache[[key]])
  ok <- encoder %in% ffmpeg_encoders() &&
    (!grepl("_vaapi$", encoder) || nzchar(vaapi_node())) &&
    run_ffmpeg(c("-hide_banner", "-loglevel", "error", encoder_input_args(encoder), "-f", "lavfi",
                 "-i", sprintf("color=c=black:s=%dx%d:r=30", as.integer(width), as.integer(height)),
                 "-frames:v", "3", output_args(encoder, default_quality(encoder)), "-f", "null", "-"),
               stdout = FALSE, stderr = FALSE) == 0L
  assign(key, ok, envir = .hm_cache)
  ok
}

resolve_encoder <- function(encoder, width, height, say) {
  if (encoder != "auto") {
    encoder_args(encoder, 0)                      # validates the name
    return(encoder)
  }
  for (enc in auto_encoders) {
    if (probe_encoder(enc, width, height)) {
      say("Encoding on the GPU (%s).", enc)
      return(enc)
    }
  }
  if (is.null(.hm_cache$told_no_gpu)) {
    message("No usable GPU encoder found: encoding on the CPU with libx264.")
    assign("told_no_gpu", TRUE, envir = .hm_cache)
  }
  "libx264"
}

# Stream raw RGBA chunk files, in order, into one ffmpeg process.
stream_chunks <- function(chunks, args) {
  con <- pipe(pipe_command(Sys.which("ffmpeg"), args, ffmpeg_env()), open = "wb")
  status <- tryCatch({
    for (path in chunks) copy_into(path, con)
    0L
  }, error = function(e) 1L)
  st <- close(con)
  if (status != 0L) return(status)
  if (is.null(st)) 0L else st
}

# Shell command line for pipe(). Windows runs it with cmd /c, which strips the
# first and last quote of a line that starts with one: an extra outer pair
# keeps the quoted program path and arguments intact.
pipe_command <- function(exe, args, env = character(), os = .Platform$OS.type) {
  type <- if (os == "windows") "cmd" else "sh"
  cmd <- paste(c(env, shQuote(exe, type), shQuote(args, type)), collapse = " ")
  if (os == "windows") paste0('"', cmd, '"') else cmd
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

raw_input_args <- function(scene, src = "-", pre = character()) {
  c("-hide_banner", "-loglevel", "error", "-y", pre, "-f", "rawvideo", "-pix_fmt", "rgba",
    "-s", sprintf("%dx%d", scene$width, scene$height), "-r", format(scene$fps), "-i", src)
}

# Feed the raw chunk files to ffmpeg in order. On Unix ffmpeg reads them itself
# through its concat protocol (3x faster than copying through R); the protocol
# splits on "|", so paths containing it, and Windows, use the R pipe instead.
encode_chunks <- function(chunks, scene, out_args, pre = character()) {
  direct <- .Platform$OS.type == "unix" && !any(grepl("|", chunks, fixed = TRUE))
  if (!direct) return(stream_chunks(chunks, c(raw_input_args(scene, "-", pre), out_args)))
  src <- paste0("concat:", paste(chunks, collapse = "|"))
  run_ffmpeg(c(raw_input_args(scene, src, pre), out_args))
}

write_mp4 <- function(chunks, scene, output, encoder, quality, tmp, say) {
  period_file <- file.path(tmp, "period.mp4")
  encode <- function(enc) {
    q <- if (is.null(quality)) default_quality(enc) else quality
    encode_chunks(chunks, scene, c(output_args(enc, q), period_file), encoder_input_args(enc))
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
