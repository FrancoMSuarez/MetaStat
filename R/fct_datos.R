# =========================================================================
# Datos de ejemplo, plantillas y validación de datos
# -------------------------------------------------------------------------
# Los archivos viven en inst/extdata/ejemplos e inst/extdata/plantillas,
# así se distribuyen con el paquete y funcionan sin conexión.
# =========================================================================

#' Catálogo de conjuntos de datos de ejemplo
#' @noRd
.ejemplos <- function() {
  list(
    nedocromil = list(
      archivo = "nedocromil.csv", tipo = "continuos",
      nombre = "Nedocromil sódico (17 estudios, diferencia de medias)",
      ayuda = paste(
        "Módulo: Diferencias de medias (o estandarizadas, o cociente de medias).",
        "Asignar autor = author, año = year, Ne, Me, Se, Nc, Mc, Sc.",
        "Sub-grupos: decada. Manual: capítulo 11."
      )
    ),
    molloy = list(
      archivo = "molloy_correlaciones.csv", tipo = "continuos",
      nombre = "Escrupulosidad y adherencia (16 estudios, correlaciones)",
      ayuda = paste(
        "Módulo: Correlaciones. Asignar autor = autor, año = anio, r = r, n = n.",
        "Sub-grupos: control. Manual: sección 14.2."
      )
    ),
    bcg = list(
      archivo = "bcg.csv", tipo = "discretos",
      nombre = "Vacuna BCG (13 ensayos, riesgo relativo)",
      ayuda = paste(
        "Módulo: Riesgo relativo (o Cociente de chance, Diferencia de riesgo).",
        "Asignar autor = autor, año = anio, Ee, Ne, Ec, Nc.",
        "Sub-grupos: asignacion. Meta-regresión: latitud. Manual: capítulo 12."
      )
    ),
    pritz = list(
      archivo = "pritz_proporciones.csv", tipo = "discretos",
      nombre = "Terapia hiperdinámica (14 estudios, proporciones)",
      ayuda = paste(
        "Módulo: Estimación de una proporción.",
        "Asignar autor = autor, eventos = eventos, observaciones = n.",
        "Manual: sección 14.1."
      )
    )
  )
}

#' Catálogo de plantillas descargables
#' @noRd
.plantillas <- function() {
  list(
    dos_continuos = list(
      archivo = "plantilla_dos_grupos_continuos.xlsx", tipo = "continuos",
      nombre = "Dos grupos, respuesta continua (DM, DME, cociente de medias)"
    ),
    una_media = list(
      archivo = "plantilla_una_media.xlsx", tipo = "continuos",
      nombre = "Un grupo, respuesta continua (media)"
    ),
    correlaciones = list(
      archivo = "plantilla_correlaciones.xlsx", tipo = "continuos",
      nombre = "Correlaciones"
    ),
    dos_binarios = list(
      archivo = "plantilla_dos_grupos_binarios.xlsx", tipo = "discretos",
      nombre = "Dos grupos, respuesta binaria (OR, RR, RD, arcoseno)"
    ),
    una_proporcion = list(
      archivo = "plantilla_una_proporcion.xlsx", tipo = "discretos",
      nombre = "Una proporción"
    )
  )
}

#' Opciones de un catálogo filtradas por tipo de datos (para selectInput)
#' @noRd
.opciones_catalogo <- function(catalogo, tipo = NULL) {
  sel <- Filter(function(x) is.null(tipo) || identical(x$tipo, tipo), catalogo)
  stats::setNames(names(sel), vapply(sel, `[[`, character(1), "nombre"))
}

#' Ruta de un archivo de inst/extdata
#' @noRd
.ruta_extdata <- function(...) {
  ruta <- app_sys("extdata", ...)
  if (!nzchar(ruta)) {
    # Durante el desarrollo sin instalar el paquete
    ruta <- file.path("inst", "extdata", ...)
  }
  ruta
}

#' Lee un conjunto de datos de ejemplo
#' @noRd
leer_ejemplo <- function(clave) {
  ej <- .ejemplos()[[clave]]
  if (is.null(ej)) return(NULL)
  utils::read.csv(.ruta_extdata("ejemplos", ej$archivo), stringsAsFactors = FALSE,
                  check.names = FALSE, encoding = "UTF-8")
}

# -------------------------------------------------------------------------
# Resumen al cargar un archivo
# -------------------------------------------------------------------------

#' Diagnóstico general de un data.frame recién cargado
#' @return lista con `info` (texto) y `avisos` (vector de textos)
#' @noRd
diagnosticar_datos <- function(df) {
  avisos <- character(0)
  if (is.null(df) || !is.data.frame(df)) return(list(info = NULL, avisos = avisos))

  num <- vapply(df, is.numeric, logical(1))
  info <- sprintf("%d filas y %d columnas (%d numéricas).", nrow(df), ncol(df), sum(num))

  if (ncol(df) == 1) {
    avisos <- c(avisos, paste(
      "El archivo se leyó como una sola columna:",
      "probablemente el separador de columnas no es el correcto (Coma, Punto y coma o Tab)."
    ))
  }

  # Columnas de texto que en realidad son casi todas números
  for (cn in names(df)[!num]) {
    x <- trimws(as.character(df[[cn]]))
    x <- x[!is.na(x) & x != ""]
    if (length(x) == 0) next
    v <- suppressWarnings(as.numeric(gsub(",", ".", x, fixed = TRUE)))
    frac <- mean(!is.na(v))
    if (frac >= 0.5 && frac < 1) {
      malos <- unique(x[is.na(v)])
      avisos <- c(avisos, sprintf(
        "La columna \"%s\" tiene números y también texto (%s), por eso no aparece en los menús numéricos. Reemplace esos valores por números o deje la celda vacía.",
        cn, paste0("\"", utils::head(malos, 3), "\"", collapse = ", ")
      ))
    } else if (frac == 1) {
      avisos <- c(avisos, sprintf(
        "La columna \"%s\" parece numérica pero se leyó como texto: revise el separador decimal.",
        cn
      ))
    }
  }

  # Celdas vacías en columnas numéricas
  vacias <- vapply(df[num], function(x) sum(is.na(x)), integer(1))
  vacias <- vacias[vacias > 0]
  if (length(vacias) > 0) {
    avisos <- c(avisos, paste0(
      "Celdas vacías en: ",
      paste(sprintf("%s (%d)", names(vacias), vacias), collapse = ", "),
      ". Las filas con datos faltantes en las variables del análisis se descartan al ajustar."
    ))
  }

  list(info = info, avisos = avisos)
}

# -------------------------------------------------------------------------
# Validación al ajustar un modelo
# -------------------------------------------------------------------------

#' Etiqueta de fila para los mensajes ("fila 5 (Comstock, 1974)")
#' @noRd
.etiqueta_filas <- function(df, idx) {
  fila <- rownames(df)[idx]
  if (!is.null(df$Author)) {
    paste0("fila ", fila, " (", df$Author[idx], ")")
  } else {
    paste0("fila ", fila)
  }
}

#' Valida los datos de un módulo antes de ajustar el modelo
#'
#' @param df data.frame armado por el módulo (columnas estandarizadas).
#' @param tipo "dos_continuos", "cociente_medias", "una_media", "correlacion",
#'   "dos_binarios" o "proporcion".
#' @return TRUE si se puede ajustar. Si hay errores muestra un modal y devuelve
#'   FALSE; si solo hay advertencias las muestra y devuelve TRUE.
#' @noRd
validar_datos <- function(df, tipo) {
  errores <- character(0)
  avisos  <- character(0)

  chk <- function(cond, msg, grave = TRUE) {
    cond[is.na(cond)] <- FALSE
    if (any(cond)) {
      txt <- paste0(msg, ": ", paste(.etiqueta_filas(df, which(cond)), collapse = "; "), ".")
      if (grave) errores <<- c(errores, txt) else avisos <<- c(avisos, txt)
    }
  }
  no_entero <- function(x) abs(x - round(x)) > 1e-8

  if (tipo %in% c("dos_continuos", "cociente_medias")) {
    chk(df$Ne <= 0 | df$Nc <= 0, "Tamaño de muestra menor o igual a 0")
    chk(df$Se < 0 | df$Sc < 0, "Desvío estándar negativo")
    chk(df$Se == 0 | df$Sc == 0, "Desvío estándar igual a 0 (el estudio tendría peso infinito)")
    chk(no_entero(df$Ne) | no_entero(df$Nc), "Tamaño de muestra con decimales", grave = FALSE)
    if (tipo == "cociente_medias") {
      chk(df$Me <= 0 | df$Mc <= 0,
          "Media menor o igual a 0: el cociente de medias necesita medias positivas (use diferencia de medias)")
    }
  }

  if (tipo == "una_media") {
    chk(df$N <= 0, "Tamaño de muestra menor o igual a 0")
    chk(df$Se < 0, "Desvío estándar negativo")
    chk(df$Se == 0, "Desvío estándar igual a 0 (el estudio tendría peso infinito)")
  }

  if (tipo == "correlacion") {
    chk(abs(df$r) > 1, "Correlación fuera del rango [-1, 1]")
    chk(abs(df$r) == 1, "Correlación igual a 1 o -1 (varianza nula)")
    chk(df$n <= 3, "n menor o igual a 3: con z de Fisher la varianza 1/(n - 3) no está definida", grave = FALSE)
    chk(no_entero(df$n), "Tamaño de muestra con decimales", grave = FALSE)
  }

  if (tipo == "dos_binarios") {
    chk(df$Ne <= 0 | df$Nc <= 0, "Total de un grupo menor o igual a 0")
    chk(df$Ee < 0 | df$Ec < 0, "Número de eventos negativo")
    chk(df$Ee > df$Ne | df$Ec > df$Nc, "Más eventos que unidades en un grupo (¿columnas Ee/Ne o Ec/Nc invertidas?)")
    chk(no_entero(df$Ee) | no_entero(df$Ec) | no_entero(df$Ne) | no_entero(df$Nc),
        "Eventos o totales con decimales (deben ser conteos enteros)", grave = FALSE)
    chk(df$Ee == 0 & df$Ec == 0, "Sin eventos en ambos grupos: el estudio no aporta información para OR y RR y meta lo excluye", grave = FALSE)
    chk(df$Ee == df$Ne & df$Ec == df$Nc, "Todos con evento en ambos grupos: el estudio no aporta información para OR y RR", grave = FALSE)
  }

  if (tipo == "proporcion") {
    chk(df$N <= 0, "Número de observaciones menor o igual a 0")
    chk(df$eventos < 0, "Número de eventos negativo")
    chk(df$eventos > df$N, "Más eventos que observaciones (¿columnas invertidas?)")
    chk(no_entero(df$eventos) | no_entero(df$N), "Eventos u observaciones con decimales (deben ser conteos enteros)", grave = FALSE)
  }

  if (!is.null(df$Author)) {
    dup <- duplicated(df$Author) | duplicated(df$Author, fromLast = TRUE)
    chk(dup, "Estudios con la misma etiqueta autor-año (conviene diferenciarlos, por ejemplo 2019_a y 2019_b)", grave = FALSE)
  }

  if (length(errores) > 0) {
    shiny::showModal(shiny::modalDialog(
      title = "No se puede ajustar el modelo: revise los datos",
      shiny::tags$p("Se encontraron problemas en los datos asignados. La fila es la posición del estudio en la tabla de datos, sin contar el encabezado:"),
      shiny::tags$ul(lapply(errores, shiny::tags$li)),
      if (length(avisos) > 0) shiny::tagList(
        shiny::tags$p(shiny::tags$strong("Además:")),
        shiny::tags$ul(lapply(avisos, shiny::tags$li))
      ),
      easyClose = TRUE,
      footer = shiny::modalButton("Cerrar")
    ))
    return(FALSE)
  }

  if (length(avisos) > 0) {
    shiny::showNotification(
      shiny::tagList(
        shiny::tags$strong("Revise los datos:"),
        shiny::tags$ul(lapply(avisos, shiny::tags$li))
      ),
      type = "warning", duration = 15
    )
  }
  TRUE
}
