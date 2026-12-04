#' Model Comparison UI
#' @param id Shiny module id
#' @import shiny
#' @importFrom bslib card card_header
#' @noRd
mod_model_compare_ui <- function(id) {
  ns <- NS(id)
  tagList(
    bslib::card(
      bslib::card_header(
        class = "d-flex justify-content-between align-items-center flex-wrap gap-2",
        span("Comparación de modelos ajustados"),
        div(
          class = "d-flex gap-2",
          downloadButton(ns("dl_csv"), "Descargar tabla (CSV)", class = "btn-outline-primary btn-sm"),
          actionButton(ns("clear_models"), "Limpiar modelos", class = "btn-outline-danger btn-sm", icon = icon("trash"))
        )
      ),
      uiOutput(ns("empty_msg")),
      DT::dataTableOutput(ns("tbl"))
    ),
    uiOutput(ns("plot_card_ui")),
    uiOutput(ns("subgroups_card_ui"))
  )
}

#' Model Comparison Server
#' @param id Shiny module id
#' @param models_store reactiveValues() that holds $models list and $order vector
#' @noRd
mod_model_compare_server <- function(id, models_store) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    ordered_keys <- reactive({
      ord <- models_store$order
      avail <- names(models_store$models)
      if (!is.null(ord) && length(ord) > 0) {
        intersect(ord, avail)
      } else {
        avail
      }
    })

    compare_tbl <- reactive({
      keys <- ordered_keys()
      if (length(keys) == 0) return(NULL)
      rows <- lapply(keys, function(lbl) {
        m <- models_store$models[[lbl]]
        row <- extract_model_metrics(m)
        cbind(Modelo = lbl, row, stringsAsFactors = FALSE)
      })
      do.call(rbind, rows)
    })

    subgroups_tbl <- reactive({
      keys <- ordered_keys()
      if (length(keys) == 0) return(NULL)
      rows <- lapply(keys, function(lbl) {
        m <- models_store$models[[lbl]]
        extract_subgroup_metrics(m, model_label = lbl)
      })
      rows <- Filter(Negate(is.null), rows)
      if (length(rows) == 0) return(NULL)
      do.call(rbind, rows)
    })

    output$empty_msg <- renderUI({
      if (length(ordered_keys()) == 0) {
        div(
          class = "alert alert-info mb-0",
          "Todavía no hay modelos guardados. Ajustá al menos un modelo (efectos fijos, aleatorios o por subgrupos) presionando 'Ajustar modelo' en cualquiera de las pestañas de Meta-análisis."
        )
      }
    })

    output$tbl <- DT::renderDataTable({
      df <- compare_tbl()
      req(df)
      display_df <- df
      colnames(display_df) <- c(
        "Modelo", "Medida", "Tipo", "k",
        "Estimación", "LI 95%", "LS 95%", "LI pred. 95%", "LS pred. 95%", "EE", "p (efecto)",
        "I2 (%)", "Tau2", "Q", "p (het.)",
        "Subgrupos", "Q subgrupos", "p (subgrupos)"
      )
      dt <- DT::datatable(
        display_df,
        rownames = FALSE,
        options = list(
          pageLength = 10,
          scrollX = TRUE,
          autoWidth = TRUE,
          dom = "tip"
        ),
        style = "bootstrap5"
      )
      dt <- DT::formatRound(
        dt,
        columns = c("Estimación", "LI 95%", "LS 95%", "LI pred. 95%", "LS pred. 95%", "EE", "Tau2", "Q", "Q subgrupos"),
        digits = 4
      )
      dt <- DT::formatRound(dt, columns = c("I2 (%)"), digits = 1)
      dt <- DT::formatRound(dt, columns = c("p (efecto)", "p (het.)", "p (subgrupos)"), digits = 5)
      dt
    })

    output$plot_card_ui <- renderUI({
      df <- compare_tbl()
      req(df)
      h <- max(260, 110 + nrow(df) * 42 * .font_scale())
      bslib::card(
        bslib::card_header("Comparación visual de estimaciones"),
        plotOutput(ns("compare_plot"), height = paste0(h, "px"))
      )
    })

    output$compare_plot <- renderPlot({
      df <- compare_tbl()
      req(df)
      p <- build_compare_forest_plot(df)
      req(p)
      print(p)
    }, res = 96)

    output$subgroups_card_ui <- renderUI({
      sdf <- subgroups_tbl()
      req(sdf)
      bslib::card(
        bslib::card_header(
          class = "d-flex justify-content-between align-items-center flex-wrap gap-2",
          span("Detalle por subgrupos"),
          downloadButton(ns("dl_sub_csv"), "Descargar subgrupos (CSV)", class = "btn-outline-primary btn-sm")
        ),
        DT::dataTableOutput(ns("sub_tbl"))
      )
    })

    output$sub_tbl <- DT::renderDataTable({
      sdf <- subgroups_tbl()
      req(sdf)
      display_sdf <- sdf
      colnames(display_sdf) <- c(
        "Modelo", "Subgrupo", "k",
        "Estimación", "LI 95%", "LS 95%", "Peso (%)",
        "I2 (%)", "Tau2", "Q"
      )
      dt <- DT::datatable(
        display_sdf,
        rownames = FALSE,
        options = list(
          pageLength = 15,
          scrollX = TRUE,
          autoWidth = TRUE,
          dom = "tip"
        ),
        style = "bootstrap5"
      )
      dt <- DT::formatRound(dt, columns = c("Estimación", "LI 95%", "LS 95%", "Tau2", "Q"), digits = 4)
      dt <- DT::formatRound(dt, columns = c("Peso (%)", "I2 (%)"), digits = 1)
      dt
    })

    observeEvent(input$clear_models, {
      models_store$models <- list()
      models_store$order <- character(0)
    })

    output$dl_csv <- downloadHandler(
      filename = function() paste0("model_comparison_", Sys.Date(), ".csv"),
      content = function(file) {
        df <- compare_tbl()
        req(df)
        utils::write.csv(df, file, row.names = FALSE)
      }
    )

    output$dl_sub_csv <- downloadHandler(
      filename = function() paste0("model_subgroups_", Sys.Date(), ".csv"),
      content = function(file) {
        sdf <- subgroups_tbl()
        req(sdf)
        utils::write.csv(sdf, file, row.names = FALSE)
      }
    )
  })
}
