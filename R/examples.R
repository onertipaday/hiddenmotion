#' Bundled example silhouette sequences
#'
#' Two silhouette animations traced from Eadweard Muybridge's photographic
#' sequences in *Animal Locomotion* (1887), public domain (scans: USC Digital
#' Library, via Wikimedia Commons):
#'
#' * `"cat"`: plate 719, *Cat galloping*. One closing gallop stride.
#'   \if{html}{\figure{muybridge_cat.png}{options: width=700 alt="Cat silhouette frames"}}
#' * `"runner"`: plate 060, *Man in pelvis cloth running at a half-mile gait*
#'   (lateral view). One closing running step.
#'   \if{html}{\figure{muybridge_runner.png}{options: width=420 alt="Runner silhouette frames"}}
#'
#' The frames were segmented with BiRefNet (via `rembg`), cleaned
#' (largest component, holes filled; the runner's skull, lost against the
#' dark backdrop, was restored with an ellipse), centred on the figure's
#' centroid, and cut to the sub-sequence whose last frame best matches its
#' first, so the animation loops. The script is `data-raw/muybridge_silhouettes.py`
#' in the package sources.
#'
#' Both are folders of PNG frames (black figure on white), read by
#' [read_masks()].
#'
#' @param name `"cat"` or `"runner"`.
#' @return Path to the folder of frames.
#' @examples
#' cat_dir <- hm_example("cat")
#' length(list.files(cat_dir))
#' m <- read_masks(cat_dir)
#' image(t(m[[1]])[, nrow(m[[1]]):1], col = c("white", "black"), axes = FALSE)
#' @export
hm_example <- function(name = c("cat", "runner")) {
  name <- match.arg(name)
  system.file("extdata", paste0("muybridge_", name), package = "hiddenmotion", mustWork = TRUE)
}
