#' baujat UI Function
#'
#' @description Módulo Shiny del gráfico de Baujat (influencia y heterogeneidad).
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
#'
#' @importFrom shiny NS tagList
mod_baujat_ui <- function(id) {
  ns <- NS(id)
  tagList(
    bslib::layout_sidebar(
      sidebar = bslib::sidebar(
        width = 320,
        title = "Personalizar gráfico de Baujat",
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
          placeholder = "Ej: Estudios influyentes"
        ),
        tags$hr(),
        selectInput(
          ns("label_mode"),
          label = "Nombres de los estudios",
          choices = c(
            "Solo los 5 más influyentes" = "top5",
            "Todos" = "all",
            "Ninguno" = "none"
          ),
          selected = "top5"
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] != 'classic'", ns("plot_style")),
          checkboxInput(ns("show_ref"), "Líneas de referencia (medianas)", value = TRUE)
        ),
        tags$hr(),
        colourpicker::colourInput(ns("col_points"), label = "Color de los estudios", value = "#2C7FB8"),
        conditionalPanel(
          condition = sprintf("input['%s'] != 'classic'", ns("plot_style")),
          colourpicker::colourInput(ns("col_highlight"), label = "Color de los más influyentes", value = "#D95F02")
        ),
        tags$hr(),
        tags$small(
          class = "text-muted",
          "Eje X: cuánto aporta cada estudio a la heterogeneidad (Q). ",
          "Eje Y: cuánto cambia el efecto combinado al excluirlo. ",
          "Los estudios arriba a la derecha son los más influyentes."
        )
      ),
      bslib::card(
        full_screen = TRUE,
        bslib::card_header(
          class = "d-flex justify-content-between align-items-center flex-wrap gap-2",
          span("Gráfico de Baujat"),
          div(
            class = "d-flex gap-2",
            downloadButton(ns("download_png"), "PNG (300 dpi)", class = "btn-outline-primary btn-sm"),
            downloadButton(ns("download_pdf"), "PDF (Vector)", class = "btn-outline-secondary btn-sm"),
            downloadButton(ns("download_svg"), "SVG (Vector)", class = "btn-outline-secondary btn-sm")
          )
        ),
        plotOutput(ns("baujat_plot"), height = paste0(round(560 * .font_scale()), "px"))
      )
    )
  )
}

#' baujat Server Functions
#'
#' @param id Internal module id.
#' @param model Reactive expression que devuelve el modelo de meta.
#' @noRd
mod_baujat_server <- function(id, model) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    get_model <- reactive({
      if (is.function(model)) model() else model
    })

    opts <- reactive({
      list(
        style         = if (!is.null(input$plot_style)) input$plot_style else "modern",
        title         = if (!is.null(input$plot_title)) input$plot_title else "",
        label_mode    = if (!is.null(input$label_mode)) input$label_mode else "top5",
        show_ref      = if (!is.null(input$show_ref)) isTRUE(input$show_ref) else TRUE,
        col_points    = if (!is.null(input$col_points)) input$col_points else "#2C7FB8",
        col_highlight = if (!is.null(input$col_highlight)) input$col_highlight else "#D95F02"
      )
    })

    draw <- function() {
      m <- get_model()
      req(m)
      o <- opts()
      draw_baujat_plot(
        m,
        style = o$style, title = o$title, label_mode = o$label_mode,
        show_ref = o$show_ref, col_points = o$col_points, col_highlight = o$col_highlight
      )
    }

    output$baujat_plot <- renderPlot({
      draw()
    }, res = 96)

    make_download <- function(ext, mime) {
      downloadHandler(
        filename = function() paste0("baujat_plot_", Sys.Date(), ".", ext),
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
# mod_baujat_ui("baujat_1")

## To be copied in the server
# mod_baujat_server("baujat_1")
