#' fileInput UI Function
#'
#' @description Panel de carga de datos: archivo propio, datos de ejemplo y
#'   plantillas descargables.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
#'
#' @importFrom shiny NS tagList
#' @import readxl
#'
mod_fileInput_ui <- function(id) {
  ns <- NS(id)
  tagList(
    tags$h6(icon("file-import"), " Cargar un archivo", class = "fw-bold"),
    fileInput(ns("file1"), "Elige un archivo (csv, Excel, txt)",
              multiple = FALSE,
              accept = c("text/csv",
                         "text/comma-separated-values,text/plain",
                         ".csv", ".xlsx", ".xls", ".txt")),
    checkboxInput(ns("header"), "Encabezado", TRUE),
    radioButtons(ns("sep"), "Separador de columnas",
                 choices = c(Coma = ",",
                             "Punto y coma" = ";",
                             Tab = "\t"),
                 selected = ","),
    radioButtons(ns("decimal"), "Separador decimal",
                 choices = c(Punto = ".",
                             Coma = ","),
                 selected = "."),
    tags$hr(),
    tags$h6(icon("flask"), " Datos de ejemplo", class = "fw-bold"),
    selectInput(ns("ejemplo"), NULL, choices = c("Elegir un ejemplo..." = "")),
    actionButton(ns("cargar_ejemplo"), "Cargar ejemplo", class = "btn-outline-primary btn-sm w-100"),
    tags$hr(),
    tags$h6(icon("table"), " Plantillas en Excel", class = "fw-bold"),
    selectInput(ns("plantilla"), NULL, choices = c("Elegir una plantilla..." = "")),
    downloadButton(ns("bajar_plantilla"), "Descargar plantilla", class = "btn-outline-secondary btn-sm w-100"),
    tags$small(class = "text-muted d-block mt-1",
               "Cada plantilla trae las columnas ya nombradas y una hoja de instrucciones.")
  )
}

#' Panel de estado de los datos (origen, resumen y avisos)
#' @noRd
mod_fileInput_status_ui <- function(id) {
  ns <- NS(id)
  uiOutput(ns("estado"))
}

#' fileInput Server Functions
#'
#' @param id Internal module id.
#' @param data_type Reactive que devuelve "continuos" o "discretos" (o NULL).
#' @noRd
mod_fileInput_server <- function(id, data_type = reactive(NULL)) {
  moduleServer(id, function(input, output, session) {

    # ---- Archivo propio -------------------------------------------------
    file_df <- reactive({
      req(input$file1)
      tryCatch(
        {
          if (grepl("\\.csv$", input$file1$name, ignore.case = TRUE)) {
            df <- utils::read.csv(input$file1$datapath, header = input$header, sep = input$sep,
                                  dec = if (input$decimal != input$sep) input$decimal else ".")
          } else if (grepl("\\.xlsx$|\\.xls$", input$file1$name, ignore.case = TRUE)) {
            df <- readxl::read_excel(input$file1$datapath, col_names = input$header)
          } else if (grepl("\\.txt$", input$file1$name, ignore.case = TRUE)) {
            df <- utils::read.table(input$file1$datapath, header = input$header, sep = input$sep,
                                    dec = if (input$decimal != input$sep) input$decimal else ".")
          } else {
            df <- NULL
          }

          if (input$decimal == ",") {
            df <- df  |>
              dplyr::mutate_if(~ all(grepl("^-?[0-9]+(,[0-9]+)?$", .)), ~ as.numeric(gsub(",", ".", .)))
          } else {
            df <- df  |>
              dplyr::mutate_if(~ all(grepl("^-?[0-9]+(\\.[0-9]+)?$", .)), as.numeric)
          }
          as.data.frame(df)
        },
        error = function(e) {
          stop(safeError(e))
        }
      )
    })

    # ---- Origen de los datos: archivo o ejemplo -------------------------
    origen <- reactiveVal(NULL)   # "archivo" o la clave del ejemplo

    observeEvent(input$file1, origen("archivo"))

    observeEvent(input$cargar_ejemplo, {
      req(nzchar(input$ejemplo))
      origen(input$ejemplo)
    })

    data <- reactive({
      o <- origen()
      req(o)
      if (identical(o, "archivo")) file_df() else leer_ejemplo(o)
    })

    # ---- Menús filtrados por tipo de datos ------------------------------
    observe({
      tipo <- data_type()
      updateSelectInput(session, "ejemplo",
                        choices = c("Elegir un ejemplo..." = "", .opciones_catalogo(.ejemplos(), tipo)))
      updateSelectInput(session, "plantilla",
                        choices = c("Elegir una plantilla..." = "", .opciones_catalogo(.plantillas(), tipo)))
    })

    # ---- Descarga de plantillas -----------------------------------------
    output$bajar_plantilla <- downloadHandler(
      filename = function() {
        pl <- .plantillas()[[input$plantilla]]
        if (is.null(pl)) "plantilla_metastat.xlsx" else pl$archivo
      },
      content = function(file) {
        pl <- .plantillas()[[input$plantilla]]
        if (is.null(pl)) {
          showNotification("Elija una plantilla en el menú antes de descargar.", type = "warning")
          req(FALSE)
        }
        file.copy(.ruta_extdata("plantillas", pl$archivo), file, overwrite = TRUE)
      },
      contentType = "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet"
    )

    # ---- Estado: origen, resumen y avisos -------------------------------
    output$estado <- renderUI({
      o <- origen()
      if (is.null(o)) {
        return(div(
          class = "alert alert-light border mb-2",
          icon("circle-info"), " Cargue un archivo propio o elija un ",
          tags$strong("ejemplo"), " en el panel izquierdo. ",
          "Si va a preparar sus datos, descargue una ", tags$strong("plantilla"), "."
        ))
      }
      df <- tryCatch(data(), error = function(e) NULL)
      if (is.null(df)) return(NULL)
      dx <- diagnosticar_datos(df)

      encabezado <- if (identical(o, "archivo")) {
        tagList(icon("file"), tags$strong(" Archivo: "), input$file1$name, ". ", dx$info)
      } else {
        ej <- .ejemplos()[[o]]
        tagList(
          icon("flask"), tags$strong(" Ejemplo: "), ej$nombre, ". ", dx$info,
          tags$br(), tags$small(class = "text-muted", ej$ayuda)
        )
      }

      tagList(
        div(class = "alert alert-primary py-2 mb-2", encabezado),
        if (length(dx$avisos) > 0) div(
          class = "alert alert-warning py-2 mb-2",
          tags$strong(icon("triangle-exclamation"), " Revise los datos:"),
          tags$ul(class = "mb-0", lapply(dx$avisos, tags$li))
        )
      )
    })

    return(data)
  })
}

## To be copied in the UI
# mod_fileInput_ui("fileInput_1")

## To be copied in the server
# mod_fileInput_server("fileInput_1")
