skip_if_no_ffmpeg <- function() {
  skip_if(!nzchar(Sys.which("ffmpeg")) || !nzchar(Sys.which("ffprobe")), "ffmpeg not available")
}

# 120 frames, 2 background laps -> loop period 60, repeated twice
small_scene <- function(...) {
  hm_scene(read_masks(hm_example("runner")), width = 96, height = 64, fps = 30,
           duration = 4, mask_fps = 15, speed = 60, ...)
}

read_chunks <- function(paths) unlist(lapply(paths, function(p) readBin(p, "raw", file.size(p))))

test_that("bundled examples read as masks", {
  expect_gt(length(read_masks(hm_example("cat"))), 7L)
  expect_gt(length(read_masks(hm_example("runner"))), 3L)
})

test_that("raw frames are identical whatever the number of workers", {
  sc <- small_scene()
  d1 <- withr_local_dir(); d2 <- withr_local_dir()
  quiet <- function(...) NULL
  one <- read_chunks(hiddenmotion:::render_period(sc, d1, 1L, quiet))
  two <- read_chunks(hiddenmotion:::render_period(sc, d2, 2L, quiet))
  expect_equal(length(one), sc$period * 96 * 64 * 4)
  expect_identical(one, two)
})

test_that("MP4: frame count, uniform cadence and exact period repetition", {
  skip_if_no_ffmpeg()
  sc <- small_scene()
  out <- tempfile(fileext = ".mp4"); on.exit(unlink(out))
  hm_render(sc, out, workers = 2, encoder = "libx264", verbose = FALSE)
  expect_equal(sc$n_frames %/% sc$period, 2L)
  pts <- as.numeric(sub(",.*", "", system2("ffprobe", c("-v", "error", "-select_streams", "v:0",
                                          "-show_entries", "frame=pts_time", "-of", "csv=p=0",
                                          shQuote(out)), stdout = TRUE)))
  expect_length(pts, sc$n_frames)
  expect_lt(max(abs(diff(pts) - 1 / sc$fps)), 1e-3)
  md5 <- system2("ffmpeg", c("-v", "error", "-i", shQuote(out), "-f", "framemd5", "-"), stdout = TRUE)
  md5 <- sub(".*, ", "", grep("^[0-9]", md5, value = TRUE))
  expect_identical(md5[seq_len(sc$period)], md5[sc$period + seq_len(sc$period)])
})

test_that("a failing GPU encoder falls back to libx264 with a message", {
  skip_if_no_ffmpeg()
  real <- hiddenmotion:::encoder_args
  local_mocked_bindings(encoder_args = function(encoder, quality) {
    if (encoder == "h264_nvenc") c("-c:v", "no_such_encoder") else real(encoder, quality)
  })
  out <- tempfile(fileext = ".mp4"); on.exit(unlink(out))
  expect_message(hm_render(small_scene(), out, workers = 1, encoder = "h264_nvenc", verbose = FALSE),
                 "retrying on the CPU")
  expect_true(file.size(out) > 0)
})

test_that("GIF keeps the requested duration and frame count", {
  skip_if_no_ffmpeg()
  sc <- small_scene()
  out <- tempfile(fileext = ".gif"); on.exit(unlink(out))
  hm_render(sc, out, workers = 1, verbose = FALSE)
  pk <- system2("ffprobe", c("-v", "error", "-show_entries", "packet=pts,duration", "-of", "csv=p=0",
                             shQuote(out)), stdout = TRUE)
  pk <- do.call(rbind, lapply(strsplit(pk, ","), as.numeric))
  expect_equal(nrow(pk), sc$n_frames)
  expect_equal(sum(pk[, 2]) / 100, sc$n_frames / sc$fps, tolerance = 0.011)
})

test_that("hm_frame returns a raster of the canvas size", {
  r <- hm_frame(small_scene(), 0)
  expect_s3_class(r, "raster")
  expect_equal(dim(r), c(64L, 96L))
})

test_that("bad arguments fail fast", {
  sc <- small_scene()
  expect_error(hm_render(sc, "x.avi"), "must end in")
  expect_error(hidden_motion(hm_example("runner"), "x.mp4", width = 101, height = 64, fps = 30,
                             duration = 2, mask_fps = 15), "even")
  expect_error(hidden_motion(hm_example("runner"), "x.gif", fps = 60, width = 64, height = 64,
                             duration = 2, mask_fps = 15), "fps")
  t <- system.time(expect_error(hm_render(sc, tempfile(fileext = ".mp4"), encoder = "nope", workers = 1),
                                 "Unknown encoder"))[["elapsed"]]
  expect_lt(t, 1)   # rejected before any frame is drawn
})

test_that("direct (concat protocol) and piped encoder input give identical files", {
  skip_if_no_ffmpeg()
  skip_on_os("windows")
  sc <- small_scene()
  d <- withr_local_dir()
  chunks <- hiddenmotion:::render_period(sc, d, 2L, function(...) NULL)
  out_args <- function(f) c(hiddenmotion:::encoder_args("libx264", 16), "-threads", "1", f)
  a <- file.path(d, "a.mp4"); b <- file.path(d, "b.mp4")
  expect_equal(hiddenmotion:::encode_chunks(chunks, sc, out_args(a)), 0L)
  expect_equal(hiddenmotion:::stream_chunks(chunks, c(hiddenmotion:::raw_input_args(sc), out_args(b))), 0L)
  expect_identical(unname(tools::md5sum(a)), unname(tools::md5sum(b)))
})

test_that("raw frames of a travelling figure are identical whatever the number of workers", {
  sc <- small_scene(figure_motion = "travel", morph = 2)
  d1 <- withr_local_dir(); d2 <- withr_local_dir()
  quiet <- function(...) NULL
  expect_identical(read_chunks(hiddenmotion:::render_period(sc, d1, 1L, quiet)),
                   read_chunks(hiddenmotion:::render_period(sc, d2, 2L, quiet)))
})

test_that("rendering stops before drawing when tmpdir is too small or missing", {
  sc <- small_scene()
  local_mocked_bindings(free_bytes = function(dir) 1e3)
  t <- system.time(expect_error(hm_render(sc, tempfile(fileext = ".mp4"), workers = 1),
                                "temporary space"))[["elapsed"]]
  expect_lt(t, 1)
  expect_error(hm_render(sc, tempfile(fileext = ".mp4"), tmpdir = file.path(tempdir(), "nope")),
               "does not exist")
  expect_equal(hiddenmotion:::temp_bytes(sc, "gif"), 2 * sc$period * 96 * 64 * 4)
})

test_that("auto picks the first usable GPU encoder in order, else libx264", {
  cache <- hiddenmotion:::.hm_cache
  assign("told_no_gpu", TRUE, envir = cache)
  on.exit(rm("told_no_gpu", envir = cache))
  local_mocked_bindings(probe_encoder = function(encoder, width, height) encoder %in% c("h264_qsv", "h264_vaapi"))
  expect_equal(hiddenmotion:::resolve_encoder("auto", 96, 64, function(...) NULL), "h264_qsv")
  local_mocked_bindings(probe_encoder = function(encoder, width, height) FALSE)
  expect_equal(hiddenmotion:::resolve_encoder("auto", 96, 64, function(...) NULL), "libx264")
})

test_that("QSV and VA-API get NV12 input, VA-API frames are uploaded", {
  expect_match(paste(hiddenmotion:::colour_args("h264_qsv"), collapse = " "), "format=nv12 ")
  expect_match(paste(hiddenmotion:::colour_args("hevc_vaapi"), collapse = " "), "format=nv12,hwupload")
  expect_match(paste(hiddenmotion:::colour_args("libx264"), collapse = " "), "format=yuv420p ")
  expect_length(hiddenmotion:::encoder_input_args("h264_qsv"), 0L)
})

for (enc in c("h264_qsv", "hevc_qsv", "h264_vaapi", "hevc_vaapi", "h264_videotoolbox")) {
  test_that(sprintf("%s renders a valid MP4 where available", enc), {
    skip_if_no_ffmpeg()
    skip_if_not(hiddenmotion:::probe_encoder(enc, 96, 64), sprintf("%s not usable here", enc))
    sc <- small_scene()
    out <- tempfile(fileext = ".mp4"); on.exit(unlink(out))
    hm_render(sc, out, workers = 1, encoder = enc, verbose = FALSE)
    n <- system2("ffprobe", c("-v", "error", "-count_frames", "-select_streams", "v:0",
                              "-show_entries", "stream=nb_read_frames", "-of", "csv=p=0", shQuote(out)),
                 stdout = TRUE)
    expect_equal(as.integer(n), sc$n_frames)
  })
}

test_that("workers see this session's library paths", {
  cl <- hiddenmotion:::start_workers(1L)
  on.exit(parallel::stopCluster(cl))
  worker <- parallel::clusterEvalQ(cl, .libPaths())[[1]]   # the worker's own
  norm <- function(p) tolower(normalizePath(p, winslash = "/", mustWork = FALSE))
  expect_true(all(norm(.libPaths()) %in% norm(worker)),
              info = paste("worker:", paste(worker, collapse = "; "),
                           "| session:", paste(.libPaths(), collapse = "; ")))
  expect_true(parallel::clusterEvalQ(cl, requireNamespace("hiddenmotion", quietly = TRUE))[[1]])
})

test_that("pipe commands quote the program and every argument", {
  args <- c("-i", "-", "-vf", "scale=in_range=pc:out_range=tv")
  cmd <- hiddenmotion:::pipe_command("/usr/bin/ffmpeg", args, "LIBVA_MESSAGING_LEVEL=1")
  expect_identical(cmd, paste("LIBVA_MESSAGING_LEVEL=1 '/usr/bin/ffmpeg' '-i' '-' '-vf'",
                              "'scale=in_range=pc:out_range=tv'"))
})
