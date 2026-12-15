# The animated cat at the top of the README (man/figures/README-cat.gif).
# One exact loop period (3.2 s at 20 fps), quantised by ffmpeg to 16 colours
# without dithering: about 3.5 MB, against 11 MB for gifski's 256 colours on
# this noise. Run from the package root after installing.
library(hiddenmotion)

cat_masks <- read_masks(hm_example("cat"))
sc <- hm_scene(cat_masks, width = 320, height = 320, fps = 20, duration = 3.2,
               mask_fps = length(cat_masks) / 0.4)
stopifnot(sc$period == sc$n_frames)
dir <- tempfile("readme_gif_")
dir.create(dir)
for (f in seq_len(sc$period) - 1L) {
  magick::image_write(magick::image_read(hm_frame(sc, f)), file.path(dir, sprintf("f_%03d.png", f)))
}
filter <- paste0("split[a][b];[a]palettegen=max_colors=16:stats_mode=full[p];",
                 "[b][p]paletteuse=dither=none")
status <- system2("ffmpeg", shQuote(c("-v", "error", "-y", "-framerate", "20",
                                      "-i", file.path(dir, "f_%03d.png"), "-vf", filter,
                                      "-loop", "0", "man/figures/README-cat.gif")))
stopifnot(status == 0)
unlink(dir, recursive = TRUE)
cat(sprintf("man/figures/README-cat.gif: %.1f MB\n", file.size("man/figures/README-cat.gif") / 1e6))
