test_that("the studio app builds and its server computes masks and a still frame", {
  skip_if_not_installed("shiny")
  app <- hm_studio_app()
  expect_s3_class(app, "shiny.appobj")
  shiny::testServer(app, {
    session$setInputs(source = "runner", threshold = 0.5, invert = FALSE, figure_scale = 0.8,
                      speed = 1, density = 1, stick = 1, mask_fps = 30, seed = 1)
    expect_gt(length(masks()), 3L)
    expect_s3_class(preview_scene(), "hm_scene")
    expect_equal(preview_scene()$width, 360L)
  })
})
