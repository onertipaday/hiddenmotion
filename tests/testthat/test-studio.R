test_that("the studio app builds and its server computes masks and a still frame", {
  skip_if_not_installed("shiny")
  app <- hm_studio_app()
  expect_s3_class(app, "shiny.appobj")
  shiny::testServer(app, {
    session$setInputs(source = "runner", threshold = 0.5, invert = FALSE, figure_scale = 0.8,
                      figure_motion = "static", speed = 1, figure_speed = 1, density = 1, stick = 1,
                      mask_fps = 30, morph = 1, seed = 1)
    expect_gt(length(masks()), 3L)
    expect_s3_class(preview_scene(), "hm_scene")
    expect_equal(preview_scene()$width, 360L)
    session$setInputs(figure_motion = "travel", speed = 0, morph = 2)
    expect_equal(preview_scene()$figure_motion, "travel")
    expect_equal(preview_scene()$laps, 0L)
    expect_length(preview_scene()$masks, 2L * length(masks()))
  })
})
