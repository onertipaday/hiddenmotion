# hiddenmotion

Motion-defined hidden-figure illusions from a silhouette. The figure is visible
only while the video plays; pause it and the frame is uniform noise.

Background and figure are two statistically identical fields of random coloured
sticks. The background scrolls, the figure's sticks stay put. Each stick belongs
whole to one field (by its centre), so no edge, density or colour cue survives in
a single frame: the shape exists only as a difference in motion.

## Install

```r
devtools::install("hiddenmotion", build_vignettes = TRUE)
```

Needs `ffmpeg` on the PATH. With an NVIDIA GPU whose ffmpeg supports NVENC, MP4s
are encoded on the GPU; otherwise on the CPU (a message says so).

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

# interactive
hm_studio()
```

Read the walk-through: `vignette("hiddenmotion")`.

## Performance

- Only one loop period is drawn and encoded; the repeats are stream-copied.
- Drawing runs in `workers` parallel R processes (`hm_default_workers()`).
- MP4 encoding uses `h264_nvenc` when available (`hm_encoders()`), else `libx264`.

## Package sources

- `data-raw/muybridge_silhouettes.py`: builds the bundled silhouettes from the
  Muybridge plates (BiRefNet segmentation).
- `data-raw/figures.R`: silhouette strips for the help pages.
- `data-raw/benchmark.R`, `data-raw/encoder_quality.R`: timing and encoder
  fidelity measurements used in the vignette and the encoder defaults.
