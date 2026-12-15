# How well motion alone reveals the figure, for each figure_motion setting
# (and, for comparison, static with shorter sticks).
# Renders the galloping cat (540 px, 60 fps, 6 s) for each setting, then
# data-raw/motion_flow.py estimates optical flow between consecutive frames
# (OpenCV Farneback) and labels a pixel "figure" when its horizontal flow is
# closer to the figure field's velocity than to the background's. Scores
# against the true silhouette: IoU, recall of the body and of the thin parts
# (legs, tail, ears: what a 7 px opening removes), and the false-positive
# rate outside, on the frames that show the whole figure. Writes vignettes/motion_modes.csv and
# vignettes/motion_modes.png. Run from the package root after installing;
# needs uv.
library(hiddenmotion)

cat_masks <- read_masks(hm_example("cat"))
settings <- list(
  "static" = list(figure_motion = "static"),
  "opposite" = list(figure_motion = "opposite"),
  "travel, still background" = list(figure_motion = "travel", speed = 0),
  "travel, moving background" = list(figure_motion = "travel"),
  "static, sticks half as long" = list(figure_motion = "static", stick_length = c(7, 15) * 540 / 1080)
)
root <- tempfile("motion_modes_")
dir.create(root)

write_setting <- function(name, s, i) {
  sc <- do.call(hm_scene, c(list(cat_masks, width = 540, height = 540, fps = 60, duration = 6,
                                 mask_fps = length(cat_masks) / 0.4), s))
  dir <- file.path(root, sprintf("s%d", i))
  dir.create(dir)
  chunks <- hiddenmotion:::render_period(sc, dir, hm_default_workers(), function(...) NULL)
  invisible(file.append(file.path(dir, "frames.rgba"), chunks))
  # the true silhouette of each frame, where the frame shows it
  truth <- lapply(seq_len(sc$period) - 1L, function(f) {
    mi <- (f * sc$mask_ratio[1]) %/% sc$mask_ratio[2] %% length(sc$masks) + 1L
    dx <- round(hiddenmotion:::figure_offset(sc, f))
    m <- sc$masks[[mi]]
    src <- seq_len(sc$width) - dx
    out <- matrix(FALSE, sc$height, sc$width)
    ok <- src >= 1 & src <= sc$width
    out[, ok] <- m[, src[ok]]
    t(out)                                  # row-major on disk
  })
  writeBin(as.raw(unlist(truth)), file.path(dir, "truth.u8"))
  fig_vx <- switch(sc$figure_motion, static = 0,
                   opposite = sc$figure_laps * sc$field_w / sc$n_frames,
                   travel = sc$figure_laps * sc$travel_w / sc$n_frames)
  data.frame(setting = name, dir = dir, frames = sc$period, width = sc$width, height = sc$height,
             bg_vx = -sc$laps * sc$field_w / sc$n_frames, fig_vx = fig_vx)
}
meta <- do.call(rbind, Map(write_setting, names(settings), settings, seq_along(settings)))
utils::write.csv(meta, file.path(root, "meta.csv"), row.names = FALSE)

status <- system2("uv", c("run", "--script", "data-raw/motion_flow.py", root,
                          "vignettes/motion_modes.csv", "vignettes/motion_modes.png"))
stopifnot(status == 0)
print(utils::read.csv("vignettes/motion_modes.csv"), row.names = FALSE)
unlink(root, recursive = TRUE)
