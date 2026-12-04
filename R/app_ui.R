#' The application User-Interface
#'
#' @param request Internal parameter for `{shiny}`.
#'     DO NOT REMOVE.
#' @import shiny
#' @noRd
app_ui <- function(request) {
  tagList(
    # Leave this function for adding external resources
    golem_add_external_resources(),
    shinyjs::useShinyjs(),

    # Your application UI logic
    bslib::page_navbar(
      title = "MetaStat",
      id = "navbar",
      theme = bslib::bs_theme(bootswatch = "minty"),

      # Inicio
      bslib::nav_panel(
        title = "",
        icon = icon("home"),
        value = "navhome",
        mainPanel(
          style = "margin: 0 auto",
          mod_home_ui("home_1")
        )
      ),

      # Página para cargar datos
      bslib::nav_panel(
        title = "Datos",
        value = "navdata",
        icon = icon("tasks"),
        bslib::layout_sidebar(
          sidebar = bslib::sidebar(
            mod_fileInput_ui("fileInput_1")
          ),
          div(
            mod_fileInput_status_ui("fileInput_1"),
            DT::dataTableOutput("file_preview")
          )
        )
      ),

      # Meta-análisis (continuo)
      bslib::nav_menu(
        "Meta-análisis",
        value = "metCont",
        icon = icon("chart-line"),
        # Cociente de Medias
        bslib::nav_panel(
          title = "Cociente de medias",
          value = "navcociente",
          icon = icon("chart-line"),
          mod_cociente_medias_ui("cociente_medias_1")
        ),
        # Correlaciones
        bslib::nav_panel(
          title = "Correlaciones",
          value = "navcorrelaciones",
          icon = icon("chart-line"),
          mod_correlaciones_ui("correlaciones_1")
        ),
        # Diferencias de medias
        bslib::nav_panel(
          title = "Diferencias de medias",
          value = "navdif_medias",
          icon = icon("chart-line"),
          mod_difdemedias_ui("difdemedias_1")
        ),
        # Diferencias de medias estandarizadas
        bslib::nav_panel(
          title = "Diferencias de medias estandarizadas",
          value = "navdif_medias_st",
          icon = icon("chart-line"),
          mod_dm_estandar_ui("dm_estandar_1")
        ),
        # Media
        bslib::nav_panel(
          title = "Media",
          value = "navmedia",
          icon = icon("chart-line"),
          mod_medias_ui("medias_1")
        )
      ),

      # Meta-análisis (discreto)
      bslib::nav_menu(
        "Meta-análisis",
        value = "metDis",
        icon = icon("chart-bar"),
        # Cociente de chance
        bslib::nav_panel(
          title = "Cociente de chance",
          value = "navchance",
          icon = icon("chart-bar"),
          mod_chance_ui("chance_1")
        ),
        # Diferencia de arcoseno
        bslib::nav_panel(
          title = "Diferencia de arcoseno",
          value = "navarcoseno",
          icon = icon("chart-bar"),
          mod_Arcoseno_ui("Arcoseno_1")
        ),
        # Diferencia de riesgo
        bslib::nav_panel(
          title = "Diferencia de riesgo",
          value = "navdifriesgo",
          icon = icon("chart-bar"),
          mod_dif_risk_ui("dif_risk_1")
        ),
        # Estimación de una proporción
        bslib::nav_panel(
          title = "Estimación de una proporción",
          value = "navprop",
          icon = icon("chart-bar"),
          mod_proporcion_ui("proporcion_1")
        ),
        # Riesgo relativo
        bslib::nav_panel(
          title = "Riesgo relativo",
          value = "navrr",
          icon = icon("chart-bar"),
          mod_risk_rel_ui("risk_rel_1")
        )
      ),

      # Visualización
      bslib::nav_menu(
        "Visualización",
        value = "visu",
        icon = icon("tree"),
        bslib::nav_panel(
          title = "Forestplot",
          value = "navforest",
          icon = icon("tree"),
          mod_forestplot_ui("forestplot_1")
        ),
        bslib::nav_panel(
          title = "Funnelplot",
          value = "navfunel",
          icon = icon("caret-up"),
          mod_funnel_ui("funnel_1")
        ),
        bslib::nav_panel(
          title = "Baujat",
          value = "navbaujat",
          icon = icon("bullseye"),
          mod_baujat_ui("baujat_1")
        )
      ),

      # Meta-regresión
      bslib::nav_panel(
        title = "Meta-regresión",
        value = "navmetareg",
        mod_metaregresion_ui("metaregresion_1")
      ),

      # Comparar modelos (nuevo tab a nivel superior)
      bslib::nav_panel(
        title = "Comparar modelos",
        value = "navcompare",
        icon = icon("balance-scale"),
        mod_model_compare_ui("model_compare")
      )
    )
  )
}

#' Add external Resources to the Application
#'
#' This function is internally used to add external resources inside the Shiny application.
#'
#' @import shiny
#' @importFrom golem add_resource_path activate_js favicon bundle_resources
#' @noRd
golem_add_external_resources <- function() {
  add_resource_path(
    "www",
    app_sys("app/www")
  )

  tags$head(
    tags$link(rel = "shortcut icon", href = "www/favicon.png"),
    tags$link(rel = "stylesheet", type = "text/css", href = "www/style.css"),
    bundle_resources(
      path = app_sys('app/www'),
      app_title = 'MetaStat'
    )
  )
  # Add here other external resources
  # for example, you can add shinyalert::useShinyalert()
}
