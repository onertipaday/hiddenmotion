#' Interactive studio: build and tune an illusion in the browser
#'
#' A Shiny app to load a silhouette (bundled example, one image, an animated
#' GIF or several frames), check the mask, inspect a still frame, render a
#' quick preview and download the full video.
#'
#' @param ... Passed to [shiny::runApp()], e.g. `launch.browser = TRUE`.
#' @return Runs the app; `hm_studio_app()` returns the `shiny.appobj`.
#' @examples
#' if (interactive() && requireNamespace("shiny", quietly = TRUE)) {
#'   hm_studio()
#' }
#' @export
hm_studio <- function(...) {
  shiny::runApp(hm_studio_app(), ...)
}

#' @rdname hm_studio
#' @export
hm_studio_app <- function() {
  if (!requireNamespace("shiny", quietly = TRUE)) {
    stop("hm_studio() needs the 'shiny' package: install.packages('shiny').", call. = FALSE)
  }
  preview_dir <- tempfile("hm_studio_")
  dir.create(preview_dir)
  prefix <- basename(preview_dir)
  shiny::addResourcePath(prefix, preview_dir)
  shiny::shinyApp(studio_ui(prefix), studio_server(preview_dir, prefix))
}

studio_ui <- function(prefix) {
  num <- function(id, label, value, min, max, step) shiny::numericInput(id, label, value, min, max, step)
  shiny::fluidPage(
    shiny::titlePanel("hiddenmotion studio"),
    shiny::sidebarLayout(
      shiny::sidebarPanel(
        width = 4,
        shiny::h4("1. Silhouette"),
        shiny::radioButtons("source", NULL, c("Muybridge cat" = "cat", "Muybridge runner" = "runner",
                                              "Upload" = "upload"), inline = TRUE),
        shiny::conditionalPanel(
          "input.source == 'upload'",
          shiny::fileInput("files", "PNG/JPEG (one or more frames, in name order) or a GIF",
                           multiple = TRUE, accept = c(".png", ".jpg", ".jpeg", ".gif"))
        ),
        shiny::sliderInput("threshold", "Threshold", 0.05, 0.95, 0.5, 0.05),
        shiny::checkboxInput("invert", "Light figure on dark background", FALSE),
        shiny::h4("2. Look"),
        shiny::sliderInput("figure_scale", "Figure size", 0.3, 1, 0.8, 0.05),
        shiny::selectInput("figure_motion", "Figure motion",
                           c("Static (background scrolls past)" = "static",
                             "Opposite (figure texture scrolls the other way)" = "opposite",
                             "Travel (figure crosses the screen)" = "travel")),
        shiny::sliderInput("speed", "Background speed (relative; 0 = still, not with static)", 0, 3, 1, 0.25),
        shiny::conditionalPanel(
          "input.figure_motion != 'static'",
          shiny::sliderInput("figure_speed", "Figure speed (relative)", 0.25, 3, 1, 0.25)
        ),
        shiny::sliderInput("density", "Stick density (relative)", 0.5, 1.5, 1, 0.05),
        shiny::sliderInput("stick", "Stick length (relative)", 0.5, 2, 1, 0.1),
        num("mask_fps", "Animation speed (mask frames per second)", 30, 1, 120, 1),
        num("morph", "Smoothing: frames per mask frame (1 = off)", 1, 1, 8, 1),
        num("seed", "Random seed", 1, 1, 1e6, 1),
        shiny::h4("3. Render"),
        shiny::actionButton("preview", "Render preview (360 px, 4 s)", class = "btn-primary"),
        shiny::hr(),
        num("size", "Full size (px, square)", 1080, 120, 2160, 2),
        num("fps", "Frames per second", 60, 10, 60, 1),
        num("duration", "Duration (s)", 12, 1, 120, 0.1),
        shiny::checkboxInput("seamless", "Require a seamless loop", TRUE),
        shiny::radioButtons("format", NULL, c("MP4" = "mp4", "GIF (max 50 fps)" = "gif"), inline = TRUE),
        shiny::downloadButton("download", "Render and download")
      ),
      shiny::mainPanel(
        width = 8,
        shiny::fluidRow(
          shiny::column(6, shiny::h4("Mask (first frame)"), shiny::plotOutput("mask", height = "300px"),
                        shiny::textOutput("mask_info")),
          shiny::column(6, shiny::h4("A paused frame"), shiny::plotOutput("still", height = "300px"),
                        shiny::helpText("A single frame should show no trace of the figure."))
        ),
        shiny::h4("Preview"),
        shiny::uiOutput("video"),
        shiny::tags$div(
          shiny::tags$button("Play", onclick = "document.getElementById('hmvid').play()"),
          shiny::tags$button("Pause", onclick = "document.getElementById('hmvid').pause()"),
          shiny::helpText("Pause the video: the figure disappears.")
        )
      )
    )
  )
}

studio_settings <- function(input, size, fps, duration, seamless) {
  k <- size / 1080
  base <- 400 * k * fps / 60
  s <- list(width = size, height = size, fps = fps, duration = duration,
       speed = base * input$speed, figure_motion = input$figure_motion,
       figure_speed = base * input$figure_speed, figure_scale = input$figure_scale,
       mask_fps = input$mask_fps, morph = input$morph, stick_length = c(14, 30) * k * input$stick,
       stick_widths = pmax(1, round(c(3, 4, 4, 5) * k * input$stick)),
       seed = as.integer(input$seed), seamless = seamless)
  s$density <- 1.01 / (mean(s$stick_length) * mean(s$stick_widths)) * input$density
  s
}

studio_masks <- function(input) {
  if (input$source != "upload") return(read_masks(hm_example(input$source)))
  shiny::req(input$files)
  f <- input$files
  if (nrow(f) == 1L) return(read_masks(f$datapath, input$threshold, input$invert))
  dir <- tempfile("hm_frames_")
  dir.create(dir)
  file.copy(f$datapath, file.path(dir, f$name))
  read_masks(dir, input$threshold, input$invert)
}

studio_server <- function(preview_dir, prefix) {
  function(input, output, session) {
    masks <- shiny::reactive(studio_masks(input))
    preview_scene <- shiny::reactive({
      s <- studio_settings(input, 360, 30, 4, FALSE)
      do.call(hm_scene, c(list(masks()), s))
    })

    output$mask <- shiny::renderPlot({
      m <- masks()[[1]]
      graphics::par(mar = c(0, 0, 0, 0))
      graphics::image(t(m)[, nrow(m):1], col = c("white", "black"), axes = FALSE, asp = nrow(m) / ncol(m))
    })
    output$mask_info <- shiny::renderText({
      sprintf("%d frame(s), %d x %d px", length(masks()), ncol(masks()[[1]]), nrow(masks()[[1]]))
    })
    output$still <- shiny::renderPlot({
      graphics::par(mar = c(0, 0, 0, 0))
      plot(hm_frame(preview_scene(), 0))
    })

    video_file <- shiny::eventReactive(input$preview, {
      out <- file.path(preview_dir, sprintf("preview_%s.mp4", format(Sys.time(), "%H%M%OS3")))
      shiny::withProgress(message = "Rendering preview...", {
        hm_render(preview_scene(), out, verbose = FALSE)
      })
      out
    })
    output$video <- shiny::renderUI({
      src <- paste0(prefix, "/", basename(video_file()))
      shiny::tags$video(id = "hmvid", src = src, type = "video/mp4", autoplay = NA, loop = NA,
                        muted = NA, controls = NA, width = "360")
    })

    output$download <- shiny::downloadHandler(
      filename = function() paste0("hiddenmotion.", input$format),
      content = function(file) {
        s <- studio_settings(input, input$size, input$fps, input$duration, input$seamless)
        tryCatch(
          shiny::withProgress(message = "Rendering full video...", {
            tmp <- tempfile(fileext = paste0(".", input$format))
            hm_render(do.call(hm_scene, c(list(masks()), s)), tmp, verbose = FALSE)
            file.copy(tmp, file)
          }),
          error = function(e) {
            shiny::showNotification(conditionMessage(e), type = "error", duration = NULL)
            stop(e)
          }
        )
      }
    )
  }
}
