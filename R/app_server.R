#' The application server-side
#'
#' @param input,output,session Internal parameters for {shiny}.
#'     DO NOT REMOVE.
#' @import shiny
#' @noRd
app_server <- function(input, output, session) {
  # Store generated models for comparison (always store evaluated snapshots)
  models_store <- reactiveValues(models = list(), order = character(0))
  store_model <- function(label, model_obj) {
    if (is.function(model_obj)) {
      model_obj <- tryCatch(model_obj(), error = function(e) NULL)
    }
    if (is.null(model_obj)) return(invisible(NULL))

    base <- label
    i <- 1L
    uniq_label <- base
    while (!is.null(models_store$models[[uniq_label]])) {
      i <- i + 1L
      uniq_label <- paste0(base, " (", i, ")")
    }
    models_store$models[[uniq_label]] <- model_obj
    models_store$order <- c(models_store$order, uniq_label)
    shiny::showNotification(
      paste("Modelo guardado en Comparar modelos:", uniq_label),
      type = "message",
      duration = 3
    )
    invisible(uniq_label)
  }

  # Initialize the model comparison module (UI already added in app_ui)
  mod_model_compare_server("model_compare", models_store)
  # Your application server logic

  shinyjs::useShinyjs()

  selected_page <- mod_home_server("home_1")

  observeEvent(input$navbar, {
    if (input$navbar == "navhome") {
      selected_page(NULL)  # <- Esto es clave
    }
  })

  shinyjs::hide(selector = '#navbar li a[data-value="navdata"]')
  shinyjs::hide(selector = '#navbar li a[data-value="navcociente"]')
  shinyjs::hide(selector = '#navbar li a[data-value="navcorrelaciones"]')
  shinyjs::hide(selector = '#navbar li a[data-value="navdif_medias"]')
  shinyjs::hide(selector = '#navbar li a[data-value="navdif_medias_st"]')
  shinyjs::hide(selector = '#navbar li a[data-value="navmedia"]')
  shinyjs::hide(selector = '#navbar li a[data-value="visu"]')
  shinyjs::hide(selector = '#navbar li a[data-value="navforest"]')
  shinyjs::hide(selector = '#navbar li a[data-value="navchance"]')
  shinyjs::hide(selector = '#navbar li a[data-value="navarcoseno"]')
  shinyjs::hide(selector = '#navbar li a[data-value="navdifriesgo"]')
  shinyjs::hide(selector = '#navbar li a[data-value="navprop"]')
  shinyjs::hide(selector = '#navbar li a[data-value="navrr"]')
  shinyjs::hide(selector = '#navbar li a[data-value="navfunel"]')
  shinyjs::hide(selector = '#navbar li a[data-value="navbaujat"]')
  shinyjs::hide(selector = '#navbar li a[data-value="navmetareg"]')
  shinyjs::hide(selector = '#navbar li a[data-value="metCont"]')
  shinyjs::hide(selector = '#navbar li a[data-value="metDis"]')
  shinyjs::hide(selector = '#navbar li a[data-value="navcompare"]')


  observeEvent(input$navbar, {
    if (input$navbar == "navhome") {
      shinyjs::hide(selector = '#navbar li a[data-value="navdata"]')
      shinyjs::hide(selector = '#navbar li a[data-value="navcociente"]')
      shinyjs::hide(selector = '#navbar li a[data-value="navcorrelaciones"]')
      shinyjs::hide(selector = '#navbar li a[data-value="navdif_medias"]')
      shinyjs::hide(selector = '#navbar li a[data-value="navdif_medias_st"]')
      shinyjs::hide(selector = '#navbar li a[data-value="navmedia"]')
      shinyjs::hide(selector = '#navbar li a[data-value="visu"]')
      shinyjs::hide(selector = '#navbar li a[data-value="navchance"]')
      shinyjs::hide(selector = '#navbar li a[data-value="navarcoseno"]')
      shinyjs::hide(selector = '#navbar li a[data-value="navdifriesgo"]')
      shinyjs::hide(selector = '#navbar li a[data-value="navprop"]')
      shinyjs::hide(selector = '#navbar li a[data-value="navrr"]')
      shinyjs::hide(selector = '#navbar li a[data-value="navfunel"]')
      shinyjs::hide(selector = '#navbar li a[data-value="navbaujat"]')
      shinyjs::hide(selector = '#navbar li a[data-value="navmetareg"]')
      shinyjs::hide(selector = '#navbar li a[data-value="metCont"]')
      shinyjs::hide(selector = '#navbar li a[data-value="metDis"]')
      shinyjs::hide(selector = '#navbar li a[data-value="navcompare"]')

    }
  })

  observeEvent(selected_page(), {
    if (is.null(selected_page())) return()


    shinyjs::hide(selector = '#navbar li a[data-value="navdata"]')
    shinyjs::hide(selector = '#navbar li a[data-value="navcociente"]')
    shinyjs::hide(selector = '#navbar li a[data-value="navcorrelaciones"]')
    shinyjs::hide(selector = '#navbar li a[data-value="navdif_medias"]')
    shinyjs::hide(selector = '#navbar li a[data-value="navdif_medias_st"]')
    shinyjs::hide(selector = '#navbar li a[data-value="navmedia"]')
    shinyjs::hide(selector = '#navbar li a[data-value="navforest"]')
    shinyjs::hide(selector = '#navbar li a[data-value="navchance"]')
    shinyjs::hide(selector = '#navbar li a[data-value="navarcoseno"]')
    shinyjs::hide(selector = '#navbar li a[data-value="navdifriesgo"]')
    shinyjs::hide(selector = '#navbar li a[data-value="navprop"]')
    shinyjs::hide(selector = '#navbar li a[data-value="navrr"]')
    shinyjs::hide(selector = '#navbar li a[data-value="navfunel"]')
    shinyjs::hide(selector = '#navbar li a[data-value="navbaujat"]')
    shinyjs::hide(selector = '#navbar li a[data-value="navmetareg"]')
    shinyjs::hide(selector = '#navbar li a[data-value="metCont"]')
    shinyjs::hide(selector = '#navbar li a[data-value="metDis"]')
    shinyjs::hide(selector = '#navbar li a[data-value="navcompare"]')


    if (selected_page() == "continuos" ) {
      shinyjs::show(selector = '#navbar li a[data-value="metCont"]')
      shinyjs::show(selector = '#navbar li a[data-value="navdata"]')
      shinyjs::show(selector = '#navbar li a[data-value="navcociente"]')
      shinyjs::show(selector = '#navbar li a[data-value="navcorrelaciones"]')
      shinyjs::show(selector = '#navbar li a[data-value="navdif_medias"]')
      shinyjs::show(selector = '#navbar li a[data-value="navdif_medias_st"]')
      shinyjs::show(selector = '#navbar li a[data-value="navmedia"]')
      shinyjs::show(selector = '#navbar li a[data-value="navforest"]')
      shinyjs::show(selector = '#navbar li a[data-value="navfunel"]')
      shinyjs::show(selector = '#navbar li a[data-value="navbaujat"]')
      shinyjs::show(selector = '#navbar li a[data-value="navmetareg"]')
      shinyjs::show(selector = '#navbar li a[data-value="visu"]')
      shinyjs::show(selector = '#navbar li a[data-value="navcompare"]')

      updateTabsetPanel(session, "navbar", selected = "navdata")


    } else if (selected_page() == "discretos") {
      shinyjs::show(selector = '#navbar li a[data-value="metDis"]')
      shinyjs::show(selector = '#navbar li a[data-value="navdata"]')
      shinyjs::show(selector = '#navbar li a[data-value="navchance"]')
      shinyjs::show(selector = '#navbar li a[data-value="navarcoseno"]')
      shinyjs::show(selector = '#navbar li a[data-value="navdifriesgo"]')
      shinyjs::show(selector = '#navbar li a[data-value="navprop"]')
      shinyjs::show(selector = '#navbar li a[data-value="navrr"]')
      shinyjs::show(selector = '#navbar li a[data-value="navforest"]')
      shinyjs::show(selector = '#navbar li a[data-value="navfunel"]')
      shinyjs::show(selector = '#navbar li a[data-value="navbaujat"]')
      shinyjs::show(selector = '#navbar li a[data-value="navmetareg"]')
      shinyjs::show(selector = '#navbar li a[data-value="visu"]')
      shinyjs::show(selector = '#navbar li a[data-value="navcompare"]')


      updateTabsetPanel(session, "navbar", selected = "navdata")
    }
  })

  file_data <- mod_fileInput_server("fileInput_1", data_type = selected_page)

  output$file_preview <- DT::renderDataTable({
    req(file_data())
    DT::datatable(file_data())
  })




  # Shared reactive holding the most recently fitted model
  active_model <- reactiveVal(NULL)
  mounted <- new.env(parent = emptyenv())

  init_vis_once <- function() {
    if (!isTRUE(mounted$vis)) {
      mounted$vis <- TRUE
      mod_forestplot_server("forestplot_1", active_model)
      mod_funnel_server("funnel_1", active_model)
      mod_baujat_server("baujat_1", active_model)
      mod_metaregresion_server("metaregresion_1", active_model, file_data)
    }
  }

  # Lazy one-time initializer per analysis module (avoids mounting all 10 modules at startup)
  ensure_module <- function(key, server_fn, id, base_name) {
    init_vis_once()
    if (isTRUE(mounted[[key]])) return(invisible(NULL))
    mounted[[key]] <- TRUE

    mod_reactive <- server_fn(id, file_data)
    observeEvent(mod_reactive(), {
      m <- mod_reactive()
      req(m)
      active_model(m)

      is_common <- isTRUE(m$common) || (is.null(m$common) && isTRUE(m$comb.fixed))
      tipo_lbl <- if (is_common) {
        "Efectos Fijos"
      } else {
        mt <- if (!is.null(m$method.tau) && nzchar(m$method.tau)) paste0(" ", m$method.tau) else ""
        hk <- if (identical(as.character(m$method.random.ci)[1], "HK")) " + HK" else ""
        paste0("Efectos Aleatorios", mt, hk)
      }
      sub_vec <- if (!is.null(m$subgroup)) m$subgroup else m$byvar
      sub_lbl <- if (!is.null(sub_vec) && !is.null(m$subgroup.levels) && length(m$subgroup.levels) > 1) {
        paste0(" | Subgrupos (", length(m$subgroup.levels), ")")
      } else {
        ""
      }
      sm_lbl <- switch(as.character(m$sm), PLOGIT = " [logit]", PFT = " [Freeman-Tukey]", ZCOR = " [z de Fisher]", "")
      store_model(paste0(base_name, sm_lbl, " - ", tipo_lbl, sub_lbl), m)
    })
  }

  observeEvent(input$navbar, {
    switch(
      input$navbar,
      "navcociente"      = ensure_module("cociente",      mod_cociente_medias_server, "cociente_medias_1", "Cociente de medias"),
      "navcorrelaciones" = ensure_module("correlaciones", mod_correlaciones_server,   "correlaciones_1",   "Correlaciones"),
      "navdif_medias"    = ensure_module("dif_medias",    mod_difdemedias_server,     "difdemedias_1",     "Diferencia de medias"),
      "navdif_medias_st" = ensure_module("dif_medias_st", mod_dm_estandar_server,     "dm_estandar_1",     "DM estandarizada"),
      "navmedia"         = ensure_module("media",         mod_medias_server,          "medias_1",          "Media"),
      "navchance"        = ensure_module("chance",        mod_chance_server,          "chance_1",          "Cociente de chance"),
      "navarcoseno"      = ensure_module("arcoseno",      mod_Arcoseno_server,        "Arcoseno_1",        "Arcoseno"),
      "navdifriesgo"     = ensure_module("difriesgo",     mod_dif_risk_server,        "dif_risk_1",        "Diferencia de riesgo"),
      "navprop"          = ensure_module("prop",          mod_proporcion_server,      "proporcion_1",      "Proporción"),
      "navrr"            = ensure_module("rr",            mod_risk_rel_server,        "risk_rel_1",        "Riesgo relativo"),
      "navforest"        = init_vis_once(),
      "navfunel"         = init_vis_once(),
      "navbaujat"        = init_vis_once(),
      "navmetareg"       = init_vis_once(),
      NULL
    )
  })


}
