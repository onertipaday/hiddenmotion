# hiddenmotion

[![R-CMD-check](https://github.com/onertipaday/hiddenmotion/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/onertipaday/hiddenmotion/actions/workflows/R-CMD-check.yaml)

Motion-defined hidden-figure illusions from a silhouette. The figure is visible
only while the video plays; pause it and the frame is uniform noise.

<p align="center">
  <img src="man/figures/README-cat.gif" width="320" alt="Animated random coloured sticks in which a galloping cat is visible only through motion">
</p>

A galloping cat (Muybridge, 1887) hidden in noise. Take a screenshot: the cat
is gone.

Background and figure are two statistically identical fields of random coloured
sticks. The background scrolls, the figure's sticks stay put. Each stick belongs
whole to one field (by its centre), so no edge, density or colour cue survives in
a single frame: the shape exists only as a difference in motion.

## Install

From GitHub:

```r
# install.packages("remotes")
remotes::install_github("onertipaday/hiddenmotion", build_vignettes = TRUE)
```

`pak::pak("onertipaday/hiddenmotion")` also works, but does not build the
vignette.

From a local clone:

```r
devtools::install("hiddenmotion", build_vignettes = TRUE)
```

Needs `ffmpeg` on the PATH (without it the vignette is built without its
example videos). MP4s are encoded on the GPU when ffmpeg can use one (NVIDIA
NVENC, Intel Quick Sync, VA-API on Linux, Apple VideoToolbox), otherwise on
the CPU (a message says so).

## Use

```r
library(hiddenmotion)

# bundled Muybridge sequences (public domain): galloping cat, running man
hidden_motion(hm_example("cat"), "cat.mp4", mask_fps = 45)   # 18 frames per 0.4 s stride

# your own silhouette: transparent PNG, dark-on-light image, GIF or folder of frames
hidden_motion("my_animal.png", "mine.mp4")
hidden_motion("my_animal.png", "mine.gif", width = 540, height = 540, fps = 30)

# step by step
masks <- read_masks(hm_example("runner"))
sc <- hm_scene(masks, mask_fps = 15)   # 6 frames per 0.4 s step; checks the loop
plot(hm_frame(sc, 0))                  # a paused frame: no runner to be seen
hm_render(sc, "runner.mp4")            # parallel drawing, GPU encoding if available

# the runner crossing a still background, with smoothed motion between poses
hidden_motion(hm_example("runner"), "crossing.mp4", mask_fps = 15,
              figure_motion = "travel", speed = 0, morph = 4)

# interactive
hm_studio()
```

Read the walk-through: `vignette("hiddenmotion")`.

## Performance

- Only one loop period is drawn and encoded; the repeats are stream-copied.
- Drawing runs in `workers` parallel R processes (`hm_default_workers()`).
- MP4 encoding uses the first GPU encoder that works (`hm_encoders()`), else `libx264`.
- The unique frames are written to a temporary folder first (about 1.7 GB for
  the default 1080 px clip); the free space is checked, and `tmpdir` moves them.

## Package sources

- `data-raw/muybridge_silhouettes.py`: builds the bundled silhouettes from the
  Muybridge plates (BiRefNet segmentation).
- `data-raw/figures.R`: silhouette strips for the help pages.
- `data-raw/benchmark.R`, `data-raw/encoder_quality.R`: timing and encoder
  fidelity measurements used in the vignette and the encoder defaults.
- `data-raw/motion_modes.R` (with `motion_flow.py`): how well optical flow
  recovers the figure in each `figure_motion` mode.
- `data-raw/readme_gif.R`: the animation above.

## Background

- Kaplan GA (1969). Kinetic disruption of optical texture: the perception of
  depth at an edge. *Perception & Psychophysics* 6, 193–198.
  [doi:10.3758/BF03207015](https://doi.org/10.3758/BF03207015)
- Regan D, Beverley KI (1984). Figure–ground segregation by motion contrast
  and by luminance contrast. *JOSA A* 1, 433–442.
  [doi:10.1364/JOSAA.1.000433](https://doi.org/10.1364/JOSAA.1.000433)
- Shipley TF, Kellman PJ (1994). Spatiotemporal boundary formation.
  *J Exp Psychol Gen* 123, 3–20.
  [doi:10.1037/0096-3445.123.1.3](https://doi.org/10.1037/0096-3445.123.1.3)
- Muybridge E (1887). *Animal Locomotion*. Philadelphia (public domain).

More references are listed in the vignette.

## Citation

`citation("hiddenmotion")`, or the "Cite this repository" button on GitHub
(from `CITATION.cff`).

## License

Code: MIT ([LICENSE.md](LICENSE.md)). Bundled silhouettes (`inst/extdata/`,
`man/figures/`): CC0 1.0, traced from public-domain Muybridge photographs
([inst/COPYRIGHTS](inst/COPYRIGHTS)).
