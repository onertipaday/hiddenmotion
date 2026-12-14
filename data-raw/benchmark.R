# End-to-end timings for the default 1080 px, 60 fps, 12 s cat clip, and the
# drawing speed-up by number of workers. Writes vignettes/benchmark.csv and
# vignettes/scaling.csv. Run from the package root after installing:
#   Rscript data-raw/benchmark.R
library(hiddenmotion)

masks <- read_masks(hm_example("cat"))
mask_fps <- length(masks) / 0.4
scene <- function(seamless = TRUE) hm_scene(masks, mask_fps = mask_fps, seamless = seamless)

time_it <- function(label, sc, workers, encoder, reps = 3L) {
  out <- tempfile(fileext = ".mp4")
  on.exit(unlink(out))
  t <- vapply(seq_len(reps), function(i) {
    system.time(hm_render(sc, out, workers = workers, encoder = encoder, verbose = FALSE))[["elapsed"]]
  }, 0)
  data.frame(configuration = label, frames_drawn = sc$period, workers = workers,
             encoder = encoder, seconds = round(stats::median(t), 1),
             range = sprintf("%.1f-%.1f", min(t), max(t)))
}

periodic <- scene()
# a clip that does not repeat: same settings, every frame drawn (as in v0.1)
full <- periodic
full$period <- full$n_frames

runs <- list(
  time_it("every frame, 1 worker (v0.1-like)", full, 1L, "libx264"),
  time_it("one period, 1 worker", periodic, 1L, "libx264"),
  time_it("one period, default workers", periodic, hm_default_workers(), "libx264"),
  time_it("one period, default workers", periodic, hm_default_workers(), "h264_nvenc"),
  time_it("one period, default workers", periodic, hm_default_workers(), "hevc_nvenc")
)
bench <- do.call(rbind, runs)
load <- tryCatch(readLines("/proc/loadavg")[1], error = function(e) NA)
bench$note <- c(sprintf("load avg at end: %s", sub(" .*", "", load)), rep("", nrow(bench) - 1))
print(bench)
utils::write.csv(bench, "vignettes/benchmark.csv", row.names = FALSE)

# drawing only (no encoding): speed-up by number of workers
scaling <- do.call(rbind, lapply(c(1L, 2L, 4L, 6L, 8L, 12L), function(w) {
  d <- tempfile(); dir.create(d)
  s <- system.time(hiddenmotion:::render_period(periodic, d, w, function(...) NULL))[["elapsed"]]
  unlink(d, recursive = TRUE)
  data.frame(workers = w, seconds = round(s, 1), ms_per_frame = round(1000 * s / periodic$period, 1))
}))
scaling$speedup <- round(scaling$seconds[1] / scaling$seconds, 2)
print(scaling, row.names = FALSE)
utils::write.csv(scaling, "vignettes/scaling.csv", row.names = FALSE)
