#' forestplot UI Function
#'
#' @description A shiny Module.
#' @param id,input,output,session Internal parameters for {shiny}.
#' @noRd
#' @import shiny
#' @import colourpicker
#' @importFrom bslib card
#'
#' -------------------------------------------------------------------------
mod_forestplot_ui <- function(id) {
  ns <- NS(id)
  tagList(
    bslib::card(
      style = "overflow: auto; width: 100%; height: auto;",
      # Controles dinámicos (columnas + colores)
      div(
        style = "overflow-y: auto;",
        uiOutput(ns("dynamic_controls_ui"))
      ),
      # Área del gráfico
      div(
        style = "overflow-y: auto;",
        uiOutput(ns("dynamic_plot_ui"))
      ),
      # Botones de descarga
      downloadButton(ns("download_plot"),  "Descargar Forest plot (PNG)"),
      downloadButton(ns("download_plot2"), "Descargar Forest plot (PDF)")
    )
  )
}

# Carga del paquete necesario para los colourInput
library(colourpicker)

#' forestplot Server Functions
#'
#' @param id Internal module id.
#' @param model Reactive expression that returns a meta forest plot model.
#' @noRd
mod_forestplot_server <- function(id, model) {
  moduleServer(id, function(input, output, session) {

    ns <- session$ns

    ## --------------------------------------------------------------
    ## UI: controles dinámicos (columnas + colores)
    ## --------------------------------------------------------------
    output$dynamic_controls_ui <- renderUI({
      req(model())
      cols <- names(model()$data)   # todas las columnas del data frame del modelo

      tagList(
        # Selector de columnas (permite repetir)
        selectizeInput(
          ns("cols_to_show"),
          label = "Columnas a mostrar (puede repetir):",
          choices = cols,
          selected = cols,
          multiple = TRUE,
          options = list(plugins = list('remove_button'))
        ),
        # Colour pickers en fila (tres columnas)
        fluidRow(
          column(4, colourInput(ns("col_diamond"), "Color diamante", value = "blue")),
          column(4, colourInput(ns("col_square"),  "Color cuadrado",  value = "black")),
          column(4, colourInput(ns("col_line"),    "Color líneas",    value = "black"))
        )
      )
    })

    ## --------------------------------------------------------------
    ## UI: salida del plot (altura ajustable)
    ## --------------------------------------------------------------
    output$dynamic_plot_ui <- renderUI({
      req(model())
      total_studies <- length(model()$studlab)
      plot_height <- max(700, 20 + total_studies * 17)

      div(
        style = "flex-grow: 1; overflow-y: auto; border: 1px solid #ccc; padding: 2px;",
        plotOutput(ns("forest_plot"), height = paste0(plot_height, "px"))
      )
    })

    ## --------------------------------------------------------------
    ## Render del forest plot usando columnas y colores elegidos
    ## --------------------------------------------------------------
    output$forest_plot <- renderPlot({
      req(model())
      sel_cols <- if (!is.null(input$cols_to_show))
        input$cols_to_show else names(model()$data)

      tmp_mod <- model()
      tmp_mod$data <- tmp_mod$data[, sel_cols, drop = FALSE]

      col_dia  <- if (!is.null(input$col_diamond)) input$col_diamond else "blue"
      col_sq   <- if (!is.null(input$col_square))  input$col_square else "black"
      col_line <- if (!is.null(input$col_line))    input$col_line else "black"

      graphics::par(mar = c(5, 4, 5, 2))
      generate_forest_plot(
        tmp_mod,
        col.diamond      = col_dia,
        col.square       = col_sq,
        col.square.lines = col_line,
        leftcols         = sel_cols
      )
    })

    ## --------------------------------------------------------------
    ## Descarga PNG
    ## --------------------------------------------------------------
    output$download_plot <- downloadHandler(
      filename = function() paste0("forest_plot_", Sys.Date(), ".png"),
      content  = function(file) {
        req(model())
        sel_cols <- if (!is.null(input$cols_to_show))
          input$cols_to_show else names(model()$data)

        tmp_mod <- model()
        tmp_mod$data <- tmp_mod$data[, sel_cols, drop = FALSE]

        save_forest_plot_png(
          tmp_mod,
          file,
          col.diamond      = if (!is.null(input$col_diamond)) input$col_diamond else "blue",
          col.square       = if (!is.null(input$col_square)) input$col_square else "black",
          col.square.lines = if (!is.null(input$col_line)) input$col_line else "black",
          leftcols         = sel_cols
        )
      },
      contentType = "image/png"
    )

    ## --------------------------------------------------------------
    ## Descarga PDF
    ## --------------------------------------------------------------
    output$download_plot2 <- downloadHandler(
      filename = function() paste0("forest_plot_", Sys.Date(), ".pdf"),
      content  = function(file) {
        req(model())
        sel_cols <- if (!is.null(input$cols_to_show))
          input$cols_to_show else names(model()$data)

        tmp_mod <- model()
        tmp_mod$data <- tmp_mod$data[, sel_cols, drop = FALSE]

        message("Descarga iniciada, generando archivo PDF en: ", file)
        save_forest_plot_pdf(
          tmp_mod,
          file,
          col.diamond      = if (!is.null(input$col_diamond)) input$col_diamond else "blue",
          col.square       = if (!is.null(input$col_square)) input$col_square else "black",
          col.square.lines = if (!is.null(input$col_line)) input$col_line else "black",
          leftcols         = sel_cols
        )
        message("Archivo PDF generado correctamente.")
      },
      contentType = "application/pdf"
    )
  })
}
