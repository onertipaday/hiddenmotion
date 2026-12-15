# hiddenmotion 0.3.0

## New features

* `figure_motion` in `hm_scene()`: `"static"` (as before), `"opposite"` (the
  figure's sticks scroll against the background) or `"travel"` (the figure
  crosses the screen). `speed = 0` keeps the background still when the
  figure field moves; `figure_speed` sets the figure field's speed.
* `morph` in `hm_scene()` and the new `morph_masks()`: interpolated
  silhouettes between frames (clamped signed-distance blending) for smoother
  animation of sequences with few frames.
* More hardware encoders: Intel Quick Sync (`h264_qsv`, `hevc_qsv`), VA-API
  (`h264_vaapi`, `hevc_vaapi`) and Apple VideoToolbox (`h264_videotoolbox`,
  `hevc_videotoolbox`). `encoder = "auto"` tries NVENC, Quick Sync, VA-API and
  VideoToolbox in turn before `libx264`. Quick Sync and VA-API defaults are
  calibrated to the same SSIM as the others; VideoToolbox defaults are not
  (no Mac to measure on).
* `tmpdir` in `hm_render()` and `hidden_motion()`, and a free-space check
  before drawing.
* The studio app has controls for figure motion and smoothing.

## Documentation

* Vignette: figure motion modes, with an optical-flow measurement of how
  well each reveals the figure (`data-raw/motion_modes.R`), and smoothing.
  Its videos are smaller (320 px, `libx264` at quality 25): the source
  package is 1.5 MB instead of 7.4 MB.
* README: animated example, install instructions, references.
* `hm_encoders()` reports whether each default is calibrated.

# hiddenmotion 0.2.0

* Bundled Muybridge silhouettes (`hm_example()`): a galloping cat and a
  running man.
* Renders one loop period in parallel worker processes, encodes it once
  and stream-copies the repeats; seamless loops enforced by default
  (`loop_period()`).
* NVIDIA NVENC encoding with automatic fallback to `libx264`; explicit
  BT.709 colour conversion.
* `hm_studio()` Shiny app and an HTML vignette with example videos.
* API changes: `crf` became `quality`; `loop_step()` became `loop_period()`;
  `frame_segments()` takes `(scene, f)`.
