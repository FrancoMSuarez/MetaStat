#' Model Comparison UI
#' @param id Shiny module id
mod_model_compare_ui <- function(id) {
  ns <- NS(id)
  tagList(
    actionButton(ns("compare"), "Comparar modelos"),
    DT::dataTableOutput(ns("tbl")),
    downloadButton(ns("dl_csv"), "Descargar tabla (CSV)")
  )
}

#' Model Comparison Server
#' @param id Shiny module id
#' @param models_store reactiveValues() that holds $models list
mod_model_compare_server <- function(id, models_store) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Reactive table that updates whenever a new model is stored
    compare_tbl <- reactive({
      req(length(models_store$models) > 0)
      rows <- lapply(names(models_store$models), function(lbl) {
        m <- models_store$models[[lbl]]
        row <- extract_model_metrics(m)
        row$Model <- lbl
        row
      })
      do.call(rbind, rows)
    })

    output$tbl <- DT::renderDataTable({
      compare_tbl()
    }, options = list(pageLength = 5, autoWidth = TRUE))

    output$dl_csv <- downloadHandler(
      filename = function() paste0("model_comparison_", Sys.Date(), ".csv"),
      content = function(file) {
        write.csv(compare_tbl(), file, row.names = FALSE)
      }
    )
  })
}
