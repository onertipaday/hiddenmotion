# SSIM of each encoder's default quality against uncompressed frames, on 120
# frames of the default 1080 px cat scene. Prints a table; used to pick the
# defaults in encoder_table(); writes vignettes/encoder_quality.csv. Run from the
# package root after installing.
library(hiddenmotion)

masks <- read_masks(hm_example("cat"))
sc <- hm_scene(masks, mask_fps = length(masks) / 0.4, duration = 2, seamless = FALSE)
sc$period <- 120L
tmp <- tempfile(); dir.create(tmp)
chunks <- hiddenmotion:::render_period(sc, tmp, 8L, function(...) NULL)
raw <- file.path(tmp, "all.rgba")
invisible(file.append(raw, chunks))  # one raw file, chunks in order
size <- sprintf("%dx%d", sc$width, sc$height)

ssim_of <- function(encoder, q) {
  out <- file.path(tmp, paste0(encoder, ".mp4"))
  args <- c("-hide_banner", "-loglevel", "error", "-y", "-f", "rawvideo", "-pix_fmt", "rgba", "-s", size,
            "-r", "60", "-i", raw, hiddenmotion:::colour_args(), hiddenmotion:::encoder_args(encoder, q), out)
  stopifnot(system2("ffmpeg", shQuote(args)) == 0)
  log <- system2("ffmpeg", shQuote(c("-hide_banner", "-i", out, "-f", "rawvideo", "-pix_fmt", "rgba",
                                     "-s", size, "-r", "60", "-i", raw,
                                     "-lavfi", "[0:v]format=rgb24[a];[1:v]format=rgb24[b];[a][b]ssim",
                                     "-f", "null", "-")), stdout = TRUE, stderr = TRUE)
  all <- as.numeric(sub(".*All:([0-9.]+).*", "\\1", grep("SSIM", log, value = TRUE)))
  data.frame(encoder = encoder, quality = q, ssim = round(all, 4),
             mb_per_s = round(file.size(out) / 1e6 / 2, 2))
}
# quality 0 for libx264 = lossless 4:2:0: the ceiling set by chroma subsampling
grid <- rbind(data.frame(e = "libx264", q = c(0, 16)),
              data.frame(e = "h264_nvenc", q = c(20, 21, 22)),
              data.frame(e = "hevc_nvenc", q = c(22, 23, 24)))
res <- do.call(rbind, Map(ssim_of, grid$e, grid$q))
print(res, row.names = FALSE)
utils::write.csv(res, "vignettes/encoder_quality.csv", row.names = FALSE)
unlink(tmp, recursive = TRUE)
