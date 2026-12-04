#' funnel UI Function
#'
#' @description Módulo Shiny del funnel plot (sesgo de publicación).
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
#'
#' @importFrom shiny NS tagList
mod_funnel_ui <- function(id) {
  ns <- NS(id)
  tagList(
    bslib::layout_sidebar(
      sidebar = bslib::sidebar(
        width = 320,
        title = "Personalizar Funnel Plot",
        selectInput(
          ns("plot_style"),
          label = "Estilo del gráfico",
          choices = c(
            "Moderno (ggplot2)" = "modern",
            "Minimalista / Publicación (ggplot2)" = "minimal",
            "Clásico (meta)" = "classic"
          ),
          selected = "modern"
        ),
        textInput(
          ns("plot_title"),
          label = "Título (opcional)",
          value = "",
          placeholder = "Ej: Evaluación del sesgo de publicación"
        ),
        tags$hr(),
        checkboxInput(ns("show_studlab"), "Mostrar nombres de los estudios", value = FALSE),
        checkboxInput(ns("contour"), "Contornos de significación", value = FALSE),
        checkboxInput(ns("show_egger"), "Mostrar prueba de Egger", value = TRUE),
        conditionalPanel(
          condition = sprintf("input['%s'] != 'classic'", ns("plot_style")),
          checkboxInput(ns("show_ci"), "Embudo del IC 95% esperado", value = TRUE),
          checkboxInput(ns("show_center"), "Línea del efecto combinado", value = TRUE)
        ),
        tags$hr(),
        colourpicker::colourInput(ns("col_points"), label = "Color de los estudios", value = "#2C7FB8"),
        conditionalPanel(
          condition = sprintf("input['%s'] != 'classic'", ns("plot_style")),
          colourpicker::colourInput(ns("col_lines"), label = "Color del embudo", value = "#1B9E77")
        ),
        tags$hr(),
        tags$small(
          class = "text-muted",
          "Los contornos marcan las zonas donde un estudio sería significativo ",
          "(p < 0.10, 0.05, 0.01). La prueba de Egger requiere al menos 10 estudios."
        )
      ),
      bslib::card(
        full_screen = TRUE,
        bslib::card_header(
          class = "d-flex justify-content-between align-items-center flex-wrap gap-2",
          span("Funnel Plot"),
          div(
            class = "d-flex gap-2",
            downloadButton(ns("download_png"), "PNG (300 dpi)", class = "btn-outline-primary btn-sm"),
            downloadButton(ns("download_pdf"), "PDF (Vector)", class = "btn-outline-secondary btn-sm"),
            downloadButton(ns("download_svg"), "SVG (Vector)", class = "btn-outline-secondary btn-sm")
          )
        ),
        plotOutput(ns("funnel_plot"), height = paste0(round(560 * .font_scale()), "px"))
      )
    )
  )
}

#' funnel Server Functions
#'
#' @param id Internal module id.
#' @param model Reactive expression que devuelve el modelo de meta.
#' @noRd
mod_funnel_server <- function(id, model) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    get_model <- reactive({
      if (is.function(model)) model() else model
    })

    opts <- reactive({
      list(
        style        = if (!is.null(input$plot_style)) input$plot_style else "modern",
        title        = if (!is.null(input$plot_title)) input$plot_title else "",
        show_studlab = isTRUE(input$show_studlab),
        contour      = isTRUE(input$contour),
        show_egger   = isTRUE(input$show_egger),
        show_ci      = if (!is.null(input$show_ci)) isTRUE(input$show_ci) else TRUE,
        show_center  = if (!is.null(input$show_center)) isTRUE(input$show_center) else TRUE,
        col_points   = if (!is.null(input$col_points)) input$col_points else "#2C7FB8",
        col_lines    = if (!is.null(input$col_lines)) input$col_lines else "#1B9E77"
      )
    })

    draw <- function() {
      m <- get_model()
      req(m)
      o <- opts()
      draw_funnel_plot(
        m,
        style = o$style, title = o$title, show_studlab = o$show_studlab,
        show_ci = o$show_ci, show_center = o$show_center, contour = o$contour,
        show_egger = o$show_egger, col_points = o$col_points, col_lines = o$col_lines
      )
    }

    output$funnel_plot <- renderPlot({
      draw()
    }, res = 96)

    make_download <- function(ext, mime) {
      downloadHandler(
        filename = function() paste0("funnel_plot_", Sys.Date(), ".", ext),
        content = function(file) {
          req(get_model())
          save_bias_plot(draw, file, type = ext)
        },
        contentType = mime
      )
    }
    output$download_png <- make_download("png", "image/png")
    output$download_pdf <- make_download("pdf", "application/pdf")
    output$download_svg <- make_download("svg", "image/svg+xml")
  })
}

## To be copied in the UI
# mod_funnel_ui("funnel_1")

## To be copied in the server
# mod_funnel_server("funnel_1")
