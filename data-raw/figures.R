# Silhouette strips for ?hm_example (man/figures). Run from the package root
# after data-raw/muybridge_silhouettes.py:  Rscript data-raw/figures.R
strip <- function(name, height = 90) {
  files <- sort(list.files(file.path("inst/extdata", paste0("muybridge_", name)),
                           pattern = "\\.png$", full.names = TRUE))
  imgs <- magick::image_scale(magick::image_read(files), paste0("x", height))
  imgs <- magick::image_border(imgs, "white", "6x6")
  magick::image_write(magick::image_append(imgs), file.path("man/figures", paste0("muybridge_", name, ".png")))
}
invisible(lapply(c("cat", "runner"), strip))
