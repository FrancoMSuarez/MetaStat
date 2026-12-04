#' forestplot UI Function
#'
#' @description A shiny Module for aesthetic Forest Plot visualization and export.
#' @param id,input,output,session Internal parameters for {shiny}.
#' @noRd
#' @import shiny
#' @importFrom colourpicker colourInput
#' @importFrom bslib card layout_sidebar sidebar
mod_forestplot_ui <- function(id) {
  ns <- NS(id)
  tagList(
    bslib::layout_sidebar(
      sidebar = bslib::sidebar(
        width = 320,
        title = "Personalizar Forest Plot",
        selectInput(
          ns("plot_style"),
          label = "Estilo del gráfico",
          choices = c(
            "Moderno (ggplot2)" = "modern",
            "Minimalista / Publicación (ggplot2)" = "minimal",
            "Cochrane / RevMan5 (meta)" = "revman",
            "JAMA (meta)" = "jama",
            "Clásico estándar (meta)" = "standard"
          ),
          selected = "modern"
        ),
        textInput(
          ns("plot_title"),
          label = "Título (opcional)",
          value = "",
          placeholder = "Ej: Metaanálisis de eficacia..."
        ),
        selectInput(
          ns("sort_by"),
          label = "Ordenar estudios",
          choices = c(
            "Orden original" = "original",
            "Mayor a menor efecto" = "te_desc",
            "Menor a mayor efecto" = "te_asc",
            "Mayor peso (%)" = "weight_desc",
            "Alfabético" = "alpha"
          ),
          selected = "original"
        ),
        uiOutput(ns("dynamic_cols_ui")),
        tags$hr(),
        colourpicker::colourInput(
          ns("col_square"),
          label = "Color de estudios",
          value = "#2C7FB8"
        ),
        colourpicker::colourInput(
          ns("col_diamond"),
          label = "Color del diamante",
          value = "#1B9E77"
        ),
        colourpicker::colourInput(
          ns("col_line"),
          label = "Color de intervalos (IC)",
          value = "#4A5568"
        ),
        conditionalPanel(
          condition = sprintf(
            "input['%s'] == 'modern' || input['%s'] == 'minimal'",
            ns("plot_style"), ns("plot_style")
          ),
          tags$hr(),
          checkboxInput(ns("show_subgroups"), "Mostrar subgrupos (si existen)", value = TRUE),
          checkboxInput(ns("show_overall_line"), "Línea vertical del efecto global", value = TRUE),
          checkboxInput(ns("show_het"), "Mostrar heterogeneidad al pie", value = TRUE)
        )
      ),
      bslib::card(
        full_screen = TRUE,
        bslib::card_header(
          class = "d-flex justify-content-between align-items-center flex-wrap gap-2",
          span("Forest Plot"),
          div(
            class = "d-flex gap-2",
            downloadButton(ns("download_plot"), "PNG (300 dpi)", class = "btn-outline-primary btn-sm"),
            downloadButton(ns("download_plot2"), "PDF (Vector)", class = "btn-outline-secondary btn-sm"),
            downloadButton(ns("download_plot_svg"), "SVG (Vector)", class = "btn-outline-secondary btn-sm")
          )
        ),
        div(
          style = "overflow-y: auto; overflow-x: auto;",
          uiOutput(ns("dynamic_plot_ui"))
        )
      )
    )
  )
}

#' forestplot Server Functions
#'
#' @param id Internal module id.
#' @param model Reactive expression (or model object) that returns a meta model.
#' @noRd
mod_forestplot_server <- function(id, model) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    get_model <- reactive({
      if (is.function(model)) model() else model
    })

    ## --------------------------------------------------------------
    ## UI: selector dinámico de columnas opcionales
    ## --------------------------------------------------------------
    output$dynamic_cols_ui <- renderUI({
      m <- get_model()
      req(m)
      cols <- if (!is.null(m$data)) names(m$data) else character(0)
      cols <- setdiff(cols, c("studlab", ".studlab", "Author"))

      selectizeInput(
        ns("cols_to_show"),
        label = "Columnas extra a mostrar:",
        choices = cols,
        selected = character(0),
        multiple = TRUE,
        options = list(
          plugins = list("remove_button"),
          placeholder = "Opcional (ej. N, año, media)..."
        )
      )
    })

    ## --------------------------------------------------------------
    ## UI: salida del plot (altura adaptable)
    ## --------------------------------------------------------------
    output$dynamic_plot_ui <- renderUI({
      m <- get_model()
      req(m)
      total_studies <- length(m$studlab)
      sub_vec <- if (!is.null(m$subgroup)) m$subgroup else m$byvar
      n_sub <- if (!is.null(sub_vec)) length(unique(sub_vec[!is.na(sub_vec)])) else 0
      total_rows <- total_studies + (if (n_sub > 1) n_sub * 2 else 0) + 4 +
        (if (isTRUE(m$prediction) && !isTRUE(m$common)) 1 else 0)
      plot_height <- max(480, 120 + total_rows * 26 * .font_scale())

      div(
        style = "padding: 4px;",
        plotOutput(ns("forest_plot"), height = paste0(plot_height, "px"))
      )
    })

    ## --------------------------------------------------------------
    ## Helper para leer opciones actuales con valores por defecto
    ## --------------------------------------------------------------
    plot_params <- reactive({
      list(
        style             = if (!is.null(input$plot_style)) input$plot_style else "modern",
        title             = if (!is.null(input$plot_title)) input$plot_title else "",
        sort_by           = if (!is.null(input$sort_by)) input$sort_by else "original",
        leftcols          = input$cols_to_show,
        col.diamond       = if (!is.null(input$col_diamond)) input$col_diamond else "#1B9E77",
        col.square        = if (!is.null(input$col_square)) input$col_square else "#2C7FB8",
        col.square.lines  = if (!is.null(input$col_line)) input$col_line else "#4A5568",
        show_subgroups    = if (!is.null(input$show_subgroups)) isTRUE(input$show_subgroups) else TRUE,
        show_overall_line = if (!is.null(input$show_overall_line)) isTRUE(input$show_overall_line) else TRUE,
        show_het          = if (!is.null(input$show_het)) isTRUE(input$show_het) else TRUE
      )
    })

    ## --------------------------------------------------------------
    ## Render del forest plot
    ## --------------------------------------------------------------
    output$forest_plot <- renderPlot({
      m <- get_model()
      req(m)
      p <- plot_params()
      generate_forest_plot(
        model             = m,
        col.diamond       = p$col.diamond,
        col.square        = p$col.square,
        col.square.lines  = p$col.square.lines,
        leftcols          = p$leftcols,
        style             = p$style,
        title             = p$title,
        sort_by           = p$sort_by,
        show_subgroups    = p$show_subgroups,
        show_overall_line = p$show_overall_line,
        show_het          = p$show_het
      )
    }, res = 96)

    ## --------------------------------------------------------------
    ## Descarga PNG
    ## --------------------------------------------------------------
    output$download_plot <- downloadHandler(
      filename = function() paste0("forest_plot_", Sys.Date(), ".png"),
      content  = function(file) {
        m <- get_model()
        req(m)
        p <- plot_params()
        save_forest_plot_png(
          model             = m,
          file_name         = file,
          col.diamond       = p$col.diamond,
          col.square        = p$col.square,
          col.square.lines  = p$col.square.lines,
          leftcols          = p$leftcols,
          style             = p$style,
          title             = p$title,
          sort_by           = p$sort_by,
          show_subgroups    = p$show_subgroups,
          show_overall_line = p$show_overall_line,
          show_het          = p$show_het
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
        m <- get_model()
        req(m)
        p <- plot_params()
        save_forest_plot_pdf(
          model             = m,
          file_name         = file,
          col.diamond       = p$col.diamond,
          col.square        = p$col.square,
          col.square.lines  = p$col.square.lines,
          leftcols          = p$leftcols,
          style             = p$style,
          title             = p$title,
          sort_by           = p$sort_by,
          show_subgroups    = p$show_subgroups,
          show_overall_line = p$show_overall_line,
          show_het          = p$show_het
        )
      },
      contentType = "application/pdf"
    )

    ## --------------------------------------------------------------
    ## Descarga SVG
    ## --------------------------------------------------------------
    output$download_plot_svg <- downloadHandler(
      filename = function() paste0("forest_plot_", Sys.Date(), ".svg"),
      content  = function(file) {
        m <- get_model()
        req(m)
        p <- plot_params()
        save_forest_plot_svg(
          model             = m,
          file_name         = file,
          col.diamond       = p$col.diamond,
          col.square        = p$col.square,
          col.square.lines  = p$col.square.lines,
          leftcols          = p$leftcols,
          style             = p$style,
          title             = p$title,
          sort_by           = p$sort_by,
          show_subgroups    = p$show_subgroups,
          show_overall_line = p$show_overall_line,
          show_het          = p$show_het
        )
      },
      contentType = "image/svg+xml"
    )
  })
}
