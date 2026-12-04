#' utils
#'
#' @description A collection of helper functions for the MetaStat app.
#' @return Various utilities (no direct return value).
#' @noRd
#' @importFrom grDevices dev.cur dev.off pdf png svg
NULL

# -------------------------------------------------------------------------
# Helper: find column names that satisfy a filter function
# -------------------------------------------------------------------------
# -------------------------------------------------------------------------
# Escala de letra de todos los graficos de MetaStat
# -------------------------------------------------------------------------
# Cambiar este valor agranda (o achica) el texto de forest plot, funnel,
# Baujat, burbujas y comparacion de modelos. 1 = tamano original.
# Tambien puede fijarse sin tocar el codigo: options(metastat.font_scale = 1.4)
.font_scale <- function() {
  getOption("metastat.font_scale", 1.25)
}

find_vars <- function(data, filter) {
  names(data)[vapply(data, filter, logical(1))]
}

# -------------------------------------------------------------------------
# Opciones del modelo de efectos aleatorios (Hartung-Knapp, prediccion,
# tau2 comun) y retransformacion de medidas
# -------------------------------------------------------------------------

#' Panel de opciones avanzadas del modelo (se muestra solo con efectos aleatorios)
#' @noRd
random_options_ui <- function(ns) {
  conditionalPanel(
    condition = sprintf("input['%s'] == 'random'", ns("model_type")),
    tags$div(
      class = "border rounded p-2 mb-3",
      tags$strong("Opciones de efectos aleatorios"),
      checkboxInput(ns("prediction"), "Intervalo de predicción (95%)", value = TRUE),
      checkboxInput(ns("hakn"), "Ajuste de Hartung-Knapp para el IC", value = FALSE),
      checkboxInput(ns("tau_common"), HTML("&tau;&sup2; común entre subgrupos"), value = FALSE),
      tags$small(
        class = "text-muted",
        "Hartung-Knapp usa una distribución t y se recomienda con pocos estudios. ",
        "El intervalo de predicción indica dónde se espera el efecto de un nuevo estudio."
      )
    )
  )
}

#' Argumentos de meta para las opciones avanzadas
#' @noRd
random_options_args <- function(input, comb_random) {
  list(
    method.random.ci = if (isTRUE(comb_random) && isTRUE(input$hakn)) "HK" else "classic",
    prediction       = isTRUE(comb_random) && isTRUE(input$prediction),
    tau.common       = isTRUE(comb_random) && isTRUE(input$tau_common)
  )
}

#' Media armónica de n (para retransformar Freeman-Tukey)
#' @noRd
.harmonic_n <- function(n) {
  n <- as.numeric(n)
  n <- n[is.finite(n) & n > 0]
  if (length(n) == 0) return(NULL)
  1 / mean(1 / n)
}

#' Media armónica de n por subgrupo, en el orden de subgroup.levels
#' @noRd
.harmonic_n_w <- function(m) {
  if (is.null(m$subgroup) || is.null(m$subgroup.levels) || is.null(m$n)) return(NULL)
  vapply(m$subgroup.levels, function(l) {
    h <- .harmonic_n(m$n[as.character(m$subgroup) == as.character(l)])
    if (is.null(h)) NA_real_ else h
  }, numeric(1))
}

#' Retransforma valores de la escala del modelo a la escala original
#' (logit, Freeman-Tukey y z de Fisher). Para el resto devuelve x sin cambios.
#' @noRd
.bt_transf <- function(m, x, n = NULL) {
  sm <- as.character(m$sm)
  if (identical(m$backtransf, FALSE)) return(x)
  if (sm %in% c("PLOGIT", "PFT", "PAS", "PLN", "ZCOR")) {
    if (identical(sm, "PFT") && is.null(n)) n <- .harmonic_n(m$n)
    return(meta::backtransf(x, sm, n = n))
  }
  x
}

#' Tabla "Método" (estimador de tau2, IC usado y tau2 en subgrupos)
#' @noRd
.method_table <- function(m) {
  is_random <- !isTRUE(m$common)
  hk <- identical(as.character(m$method.random.ci)[1], "HK")
  has_sub <- !is.null(m$subgroup) && length(m$subgroup.levels) > 1
  res <- data.frame(
    `Estimación de la varianza` = as.character(m$method.tau)[1],
    check.names = FALSE, stringsAsFactors = FALSE
  )
  if (is_random) {
    res$`IC del efecto combinado` <- if (hk) "Hartung-Knapp (t)" else "Normal (clásico)"
    if (has_sub) {
      res$`τ² en subgrupos` <- if (isTRUE(m$tau.common)) "Común" else "Separado por subgrupo"
    }
  }
  sm_lbl <- c(PLOGIT = "Logit", PFT = "Freeman-Tukey (doble arcoseno)", PRAW = "Sin transformar",
              ZCOR = "z de Fisher", COR = "Sin transformar")
  sm <- as.character(m$sm)
  if (sm %in% names(sm_lbl)) res$`Transformación` <- unname(sm_lbl[sm])
  DT::datatable(
    res, rownames = FALSE,
    options = list(dom = "t", paging = FALSE, autoWidth = TRUE, searching = FALSE),
    style = "bootstrap4"
  )
}

#' Tabla del intervalo de predicción (NULL si no corresponde)
#' @noRd
prediction_table_ui <- function(m) {
  if (isTRUE(m$common) || !isTRUE(m$prediction)) return(NULL)
  lo <- suppressWarnings(as.numeric(m$lower.predict)[1])
  hi <- suppressWarnings(as.numeric(m$upper.predict)[1])
  if (!is.finite(lo) || !is.finite(hi)) {
    return(tagList(
      h3("Tabla 3b. Intervalo de predicción (95%)"),
      tags$p(class = "text-muted", "No se puede calcular: se necesitan al menos 3 estudios.")
    ))
  }
  bt <- .forest_effect_info(m)$backtransf
  res <- data.frame(
    Efecto = bt(m$TE.random),
    `LI predicción [95%]` = bt(lo),
    `LS predicción [95%]` = bt(hi),
    check.names = FALSE
  )
  dt <- DT::datatable(
    res, rownames = FALSE,
    options = list(dom = "t", paging = FALSE, autoWidth = TRUE, searching = FALSE),
    style = "bootstrap4"
  )
  dig <- if (as.character(m$sm) %in% c("PRAW", "PLOGIT", "PFT", "PAS", "PLN")) 3 else 2
  dt <- DT::formatRound(dt, columns = names(res), digits = dig)
  tagList(
    h3("Tabla 3b. Intervalo de predicción (95%)"),
    dt,
    tags$p(
      class = "text-muted small",
      "Rango donde se espera el efecto verdadero de un nuevo estudio, ",
      "considerando la heterogeneidad entre estudios (τ²)."
    )
  )
}

#' Encabezados de la Tabla 3: con Hartung-Knapp el estadístico es una t
#' (el nombre interno de la columna sigue siendo "Z" para DT::formatRound)
#' @noRd
stat_colnames <- function(df, m) {
  cn <- colnames(df)
  if (!isTRUE(m$common) && identical(as.character(m$method.random.ci)[1], "HK")) {
    gl <- suppressWarnings(as.numeric(m$df.random)[1])
    if (!is.finite(gl)) gl <- m$k - 1
    cn[cn == "Z"] <- sprintf("t (gl = %d)", as.integer(round(gl)))
  }
  cn
}

#' Título de la Tabla 3 según el modelo
#' @noRd
table3_title <- function(m) {
  if (isTRUE(m$common)) return("Tabla 3. Modelo de Efectos Fijos")
  hk <- identical(as.character(m$method.random.ci)[1], "HK")
  paste0("Tabla 3. Modelo de Efectos Aleatorios", if (hk) " (IC de Hartung-Knapp)" else "")
}

# -------------------------------------------------------------------------
# Extract key model metrics for comparison table
# -------------------------------------------------------------------------
.first_non_null <- function(...) {
  vals <- list(...)
  for (v in vals) {
    if (!is.null(v) && length(v) > 0) return(v)
  }
  NULL
}

.safe_num <- function(x, default = NA_real_) {
  if (is.null(x) || length(x) == 0) return(default)
  val <- suppressWarnings(as.numeric(x[1]))
  if (is.finite(val)) val else default
}

extract_model_metrics <- function(model) {
  # If model is a reactive (function/closure), evaluate it safely
  if (is.function(model)) {
    model <- tryCatch(model(), error = function(e) NULL)
  }
  if (is.null(model) || !is.list(model)) {
    return(data.frame(
      Medida = NA_character_,
      Tipo = NA_character_,
      k = NA_integer_,
      Estimacion = NA_real_,
      LI_95 = NA_real_,
      LS_95 = NA_real_,
      LI_pred = NA_real_,
      LS_pred = NA_real_,
      EE = NA_real_,
      p_efecto = NA_real_,
      I2_pct = NA_real_,
      Tau2 = NA_real_,
      Q = NA_real_,
      p_het = NA_real_,
      Subgrupos = NA_character_,
      Q_subgrupos = NA_real_,
      p_subgrupos = NA_real_,
      stringsAsFactors = FALSE
    ))
  }

  info <- .forest_effect_info(model)
  bt <- info$backtransf

  is_common <- isTRUE(model$common) || (is.null(model$common) && isTRUE(model$comb.fixed))
  tipo_lbl <- if (is_common) {
    "Efectos Fijos"
  } else {
    mt <- if (!is.null(model$method.tau) && nzchar(model$method.tau)) paste0(" (", model$method.tau, ")") else ""
    hk <- if (identical(as.character(model$method.random.ci)[1], "HK")) " + HK" else ""
    paste0("Efectos Aleatorios", mt, hk)
  }

  if (is_common) {
    te   <- .safe_num(.first_non_null(model$TE.common, model$TE.fixed))
    se   <- .safe_num(.first_non_null(model$seTE.common, model$seTE.fixed))
    lo   <- .safe_num(.first_non_null(model$lower.common, model$lower.fixed))
    hi   <- .safe_num(.first_non_null(model$upper.common, model$upper.fixed))
    pval <- .safe_num(.first_non_null(model$pval.common, model$pval.fixed))
  } else {
    te   <- .safe_num(model$TE.random)
    se   <- .safe_num(model$seTE.random)
    lo   <- .safe_num(model$lower.random)
    hi   <- .safe_num(model$upper.random)
    pval <- .safe_num(model$pval.random)
  }

  est_bt <- if (is.finite(te)) bt(te) else NA_real_
  lo_bt  <- if (is.finite(lo)) bt(lo) else NA_real_
  hi_bt  <- if (is.finite(hi)) bt(hi) else NA_real_

  sub_vec <- if (!is.null(model$subgroup)) model$subgroup else model$byvar
  has_sub <- !is.null(sub_vec) && !is.null(model$subgroup.levels) && length(model$subgroup.levels) > 1
  if (has_sub) {
    q_b <- if (is_common) {
      .safe_num(.first_non_null(model$Q.b.common, model$Q.b.fixed))
    } else {
      .safe_num(model$Q.b.random)
    }
    p_b <- if (is_common) {
      .safe_num(.first_non_null(model$pval.Q.b.common, model$pval.Q.b.fixed))
    } else {
      .safe_num(model$pval.Q.b.random)
    }
    sub_txt <- paste0(length(model$subgroup.levels), " niveles")
  } else {
    q_b <- NA_real_
    p_b <- NA_real_
    sub_txt <- "No"
  }

  data.frame(
    Medida      = if (nzchar(info$sm)) info$sm else NA_character_,
    Tipo        = tipo_lbl,
    k           = as.integer(.safe_num(model$k, NA_integer_)),
    Estimacion  = est_bt,
    LI_95       = lo_bt,
    LS_95       = hi_bt,
    LI_pred     = if (!is_common && isTRUE(model$prediction)) .safe_num(bt(.safe_num(model$lower.predict))) else NA_real_,
    LS_pred     = if (!is_common && isTRUE(model$prediction)) .safe_num(bt(.safe_num(model$upper.predict))) else NA_real_,
    EE          = se,
    p_efecto    = pval,
    I2_pct      = if (is.finite(.safe_num(model$I2))) .safe_num(model$I2) * 100 else NA_real_,
    Tau2        = .safe_num(model$tau2),
    Q           = .safe_num(model$Q),
    p_het       = .safe_num(model$pval.Q),
    Subgrupos   = sub_txt,
    Q_subgrupos = q_b,
    p_subgrupos = p_b,
    stringsAsFactors = FALSE
  )
}

# -------------------------------------------------------------------------
# Extract per-subgroup metrics for models with subgroups
# -------------------------------------------------------------------------
extract_subgroup_metrics <- function(model, model_label = "Modelo") {
  if (is.function(model)) {
    model <- tryCatch(model(), error = function(e) NULL)
  }
  if (is.null(model) || !is.list(model)) return(NULL)

  sub_vec <- if (!is.null(model$subgroup)) model$subgroup else model$byvar
  if (is.null(sub_vec) || is.null(model$subgroup.levels) || length(model$subgroup.levels) <= 1) {
    return(NULL)
  }

  info <- .forest_effect_info(model)
  bt <- info$backtransf
  is_common <- isTRUE(model$common) || (is.null(model$common) && isTRUE(model$comb.fixed))
  lvls <- as.character(model$subgroup.levels)
  n_sub <- length(lvls)

  k_w <- if (!is.null(model$k.w) && length(model$k.w) == n_sub) {
    as.integer(model$k.w)
  } else {
    vapply(lvls, function(l) sum(as.character(sub_vec) == l, na.rm = TRUE), integer(1))
  }

  if (is_common) {
    te_w <- .first_non_null(model$TE.common.w, model$TE.fixed.w)
    lo_w <- .first_non_null(model$lower.common.w, model$lower.fixed.w)
    hi_w <- .first_non_null(model$upper.common.w, model$upper.fixed.w)
    w_w  <- .first_non_null(model$w.common.w, model$w.fixed.w)
  } else {
    te_w <- model$TE.random.w
    lo_w <- model$lower.random.w
    hi_w <- model$upper.random.w
    w_w  <- model$w.random.w
  }

  w_pct <- if (!is.null(w_w) && sum(w_w, na.rm = TRUE) > 0) {
    100 * as.numeric(w_w) / sum(as.numeric(w_w), na.rm = TRUE)
  } else {
    rep(NA_real_, n_sub)
  }

  i2_w <- if (!is.null(model$I2.w)) as.numeric(model$I2.w) * 100 else rep(NA_real_, n_sub)
  tau2_w <- if (!is.null(model$tau2.w)) {
    as.numeric(model$tau2.w)
  } else if (!is.null(model$tau.w)) {
    as.numeric(model$tau.w)^2
  } else {
    rep(NA_real_, n_sub)
  }
  q_w <- if (!is.null(model$Q.w)) as.numeric(model$Q.w) else rep(NA_real_, n_sub)

  data.frame(
    Modelo     = rep(model_label, n_sub),
    Subgrupo   = lvls,
    k          = k_w,
    Estimacion = if (!is.null(te_w)) bt(as.numeric(te_w)) else rep(NA_real_, n_sub),
    LI_95      = if (!is.null(lo_w)) bt(as.numeric(lo_w)) else rep(NA_real_, n_sub),
    LS_95      = if (!is.null(hi_w)) bt(as.numeric(hi_w)) else rep(NA_real_, n_sub),
    Peso_pct   = w_pct,
    I2_pct     = i2_w,
    Tau2       = tau2_w,
    Q          = q_w,
    stringsAsFactors = FALSE
  )
}

# -------------------------------------------------------------------------
# Build comparative plot across stored models
# -------------------------------------------------------------------------
build_compare_forest_plot <- function(compare_df) {
  df <- compare_df[is.finite(compare_df$Estimacion) &
                     is.finite(compare_df$LI_95) &
                     is.finite(compare_df$LS_95), , drop = FALSE]
  if (nrow(df) == 0) return(NULL)

  fs <- .font_scale()
  df$Modelo <- factor(df$Modelo, levels = rev(df$Modelo))
  # Determine null line (1 if all measures are ratio-type, else 0)
  ratio_sms <- c("ROM", "OR", "RR", "HR", "IRR", "DOR")
  all_ratio <- all(df$Medida %in% ratio_sms)
  null_x <- if (all_ratio) 1 else 0

  tipo_lvls <- unique(as.character(df$Tipo))
  pal_cols <- ifelse(tipo_lvls == "Efectos Fijos", "#2C7FB8", "#1B9E77")
  names(pal_cols) <- tipo_lvls

  p <- ggplot2::ggplot(df, ggplot2::aes(x = Estimacion, y = Modelo, color = Tipo)) +
    ggplot2::geom_vline(xintercept = null_x, linetype = "solid", color = "#64748B", linewidth = 0.7) +
    ggplot2::geom_segment(
      ggplot2::aes(x = LI_95, xend = LS_95, y = Modelo, yend = Modelo),
      linewidth = 1.0, lineend = "round"
    ) +
    ggplot2::geom_point(shape = 18, size = 4.5) +
    ggplot2::geom_text(
      ggplot2::aes(
        x = LS_95,
        label = sprintf("  %.3f [%.3f; %.3f]", Estimacion, LI_95, LS_95)
      ),
      hjust = 0, size = 3.4 * fs, show.legend = FALSE
    ) +
    ggplot2::scale_color_manual(values = pal_cols) +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::labs(
      title = "Comparación visual de estimaciones globales (IC 95%)",
      x = "Estimación global",
      y = NULL,
      color = "Tipo de modelo"
    ) +
    ggplot2::theme_minimal(base_size = 12 * fs) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_line(color = "#F1F5F9"),
      plot.title = ggplot2::element_text(face = "bold", size = 13 * fs),
      axis.text.y = ggplot2::element_text(face = "bold", color = "#0F172A"),
      legend.position = "bottom",
      plot.margin = ggplot2::margin(t = 10, r = 95 * fs, b = 10, l = 10)
    )

  if (all_ratio && all(df$LI_95 > 0)) {
    p <- p + ggplot2::scale_x_log10()
  }
  p
}

# -------------------------------------------------------------------------
# Internal helpers for aesthetic ggplot2 forest plots
# -------------------------------------------------------------------------
.forest_effect_info <- function(model) {
  sm <- if (!is.null(model$sm)) as.character(model$sm) else ""
  backtransf <- if (!is.null(model$backtransf)) isTRUE(model$backtransf) else TRUE

  label_map <- c(
    ROM    = "Cociente de medias (ROM)",
    OR     = "Odds Ratio (OR)",
    RR     = "Riesgo Relativo (RR)",
    HR     = "Hazard Ratio (HR)",
    IRR    = "Tasa de Incidencia (IRR)",
    DOR    = "Diagnostic Odds Ratio (DOR)",
    RD     = "Diferencia de riesgo (RD)",
    ASD    = "Diferencia de arcoseno (ASD)",
    MD     = "Diferencia de medias (MD)",
    SMD    = "Diferencia de medias estandarizada (SMD)",
    COR    = "Correlación (r)",
    ZCOR   = "Correlación (r)",
    PRAW   = "Proporción",
    PLOGIT = "Proporción",
    PFT    = "Proporción",
    PAS    = "Proporción",
    MRAW   = "Media"
  )
  axis_label <- if (sm %in% names(label_map)) unname(label_map[sm]) else paste0("Efecto (", sm, ")")

  ratio_sms <- c("ROM", "OR", "RR", "HR", "IRR", "DOR")
  is_log <- backtransf && (sm %in% ratio_sms)

  bt_fn <- function(x, n = NULL) {
    if (!backtransf) return(x)
    if (sm %in% ratio_sms) return(exp(x))
    if (sm == "ZCOR") return(tanh(x))
    if (sm == "PLOGIT") return(stats::plogis(x))
    if (sm %in% c("PFT", "PAS", "PLN")) {
      if (is.null(n)) n <- .harmonic_n(model$n)
      return(meta::backtransf(x, sm, n = n))
    }
    x
  }

  null_val <- if (is_log) {
    1
  } else if (sm %in% c("PRAW", "PLOGIT", "PFT", "PAS", "MRAW")) {
    NA_real_
  } else {
    0
  }

  list(
    sm = sm,
    axis_label = axis_label,
    is_log = is_log,
    backtransf = bt_fn,
    null_val = null_val
  )
}

.forest_format_col <- function(vec) {
  if (is.numeric(vec)) {
    vapply(vec, function(v) {
      if (is.na(v)) return("-")
      if (abs(v - round(v)) < 1e-8 && abs(v) < 1e9) {
        as.character(round(v))
      } else {
        formatC(v, digits = 2, format = "f")
      }
    }, character(1))
  } else {
    out <- as.character(vec)
    out[is.na(out) | out == ""] <- "-"
    out
  }
}

.forest_order_indices <- function(idx, te_vec, w_vec, labels, sort_by) {
  if (length(idx) <= 1 || is.null(sort_by) || sort_by == "original") return(idx)
  ord <- switch(
    sort_by,
    "te_desc"     = order(-te_vec[idx], na.last = TRUE),
    "te_asc"      = order(te_vec[idx], na.last = TRUE),
    "weight_desc" = order(-w_vec[idx], na.last = TRUE),
    "alpha"       = order(tolower(as.character(labels[idx])), na.last = TRUE),
    seq_along(idx)
  )
  idx[ord]
}

.forest_build_rows <- function(model,
                               leftcols = NULL,
                               sort_by = "original",
                               show_subgroups = TRUE) {
  info <- .forest_effect_info(model)
  bt <- info$backtransf

  k <- length(model$TE)
  studlab <- if (!is.null(model$studlab) && length(model$studlab) == k) {
    as.character(model$studlab)
  } else {
    paste("Estudio", seq_len(k))
  }

  use_common <- isTRUE(model$common) || (is.null(model$common) && isTRUE(model$comb.fixed))
  use_random <- isTRUE(model$random) || (is.null(model$random) && isTRUE(model$comb.random))
  if (!use_common && !use_random) use_random <- TRUE

  # Primary weights
  w_raw <- if (use_random && !is.null(model$w.random)) {
    model$w.random
  } else if (!is.null(model$w.common)) {
    model$w.common
  } else {
    rep(1, k)
  }
  w_sum <- sum(w_raw, na.rm = TRUE)
  w_pct <- if (is.finite(w_sum) && w_sum > 0) 100 * w_raw / w_sum else rep(100 / k, k)

  n_i      <- if (!is.null(model$n) && length(model$n) == k) model$n else NULL
  te_bt    <- bt(model$TE, n_i)
  lower_bt <- bt(model$lower, n_i)
  upper_bt <- bt(model$upper, n_i)
  n_w      <- .harmonic_n_w(model)

  # Extra columns selected by user (avoid duplicating studlab/Author if redundant)
  extra_df <- NULL
  if (!is.null(model$data) && !is.null(leftcols) && length(leftcols) > 0) {
    valid_cols <- intersect(leftcols, names(model$data))
    # Avoid repeating the exact author column already displayed as Estudio
    valid_cols <- setdiff(valid_cols, c("studlab", ".studlab"))
    if ("Author" %in% valid_cols && identical(as.character(model$data$Author), studlab)) {
      valid_cols <- setdiff(valid_cols, "Author")
    }
    if (length(valid_cols) > 0 && nrow(model$data) == k) {
      extra_df <- as.data.frame(
        lapply(model$data[, valid_cols, drop = FALSE], .forest_format_col),
        stringsAsFactors = FALSE,
        check.names = FALSE
      )
    }
  }

  # Subgroups detection
  sub_vec <- if (!is.null(model$subgroup)) model$subgroup else model$byvar
  has_subgroups <- isTRUE(show_subgroups) &&
    !is.null(sub_vec) &&
    length(sub_vec) == k &&
    length(unique(sub_vec[!is.na(sub_vec)])) > 1 &&
    !is.null(model$subgroup.levels)

  rows_list <- list()
  add_row <- function(row_type, label, est = NA_real_, lower = NA_real_,
                      upper = NA_real_, weight = NA_real_, study_idx = NA_integer_) {
    rows_list[[length(rows_list) + 1L]] <<- list(
      row_type  = row_type,
      label     = label,
      est       = est,
      lower     = lower,
      upper     = upper,
      weight    = weight,
      study_idx = study_idx
    )
  }

  if (has_subgroups) {
    levels_vec <- model$subgroup.levels
    for (s_i in seq_along(levels_vec)) {
      lvl <- levels_vec[s_i]
      idx <- which(as.character(sub_vec) == as.character(lvl))
      if (length(idx) == 0) next
      idx <- .forest_order_indices(idx, te_bt, w_pct, studlab, sort_by)

      add_row("subgroup_header", as.character(lvl))
      for (i in idx) {
        add_row("study", studlab[i], te_bt[i], lower_bt[i], upper_bt[i], w_pct[i], i)
      }

      if (use_random && !is.null(model$TE.random.w)) {
        sub_est <- bt(model$TE.random.w[s_i], if (!is.null(n_w)) n_w[s_i] else NULL)
        sub_lo  <- bt(model$lower.random.w[s_i], if (!is.null(n_w)) n_w[s_i] else NULL)
        sub_hi  <- bt(model$upper.random.w[s_i], if (!is.null(n_w)) n_w[s_i] else NULL)
      } else if (!is.null(model$TE.common.w)) {
        sub_est <- bt(model$TE.common.w[s_i], if (!is.null(n_w)) n_w[s_i] else NULL)
        sub_lo  <- bt(model$lower.common.w[s_i], if (!is.null(n_w)) n_w[s_i] else NULL)
        sub_hi  <- bt(model$upper.common.w[s_i], if (!is.null(n_w)) n_w[s_i] else NULL)
      } else {
        sub_est <- NA_real_; sub_lo <- NA_real_; sub_hi <- NA_real_
      }
      sub_w <- sum(w_pct[idx], na.rm = TRUE)
      if (is.finite(sub_est)) {
        add_row("subgroup_summary", paste0("Subtotal: ", lvl), sub_est, sub_lo, sub_hi, sub_w)
      }
    }
  } else {
    idx <- .forest_order_indices(seq_len(k), te_bt, w_pct, studlab, sort_by)
    for (i in idx) {
      add_row("study", studlab[i], te_bt[i], lower_bt[i], upper_bt[i], w_pct[i], i)
    }
  }

  # Overall summary row(s)
  if (use_common) {
    ov_est <- bt(if (!is.null(model$TE.common)) model$TE.common else model$TE.fixed)
    ov_lo  <- bt(if (!is.null(model$lower.common)) model$lower.common else model$lower.fixed)
    ov_hi  <- bt(if (!is.null(model$upper.common)) model$upper.common else model$upper.fixed)
    if (is.finite(ov_est)) {
      add_row("overall", "Efecto Fijo (Total)", ov_est, ov_lo, ov_hi, 100)
    }
  }
  if (use_random) {
    ov_est <- bt(model$TE.random)
    ov_lo  <- bt(model$lower.random)
    ov_hi  <- bt(model$upper.random)
    if (is.finite(ov_est)) {
      add_row("overall", "Efecto Aleatorio (Total)", ov_est, ov_lo, ov_hi, 100)
    }
    pr_lo <- suppressWarnings(as.numeric(model$lower.predict)[1])
    pr_hi <- suppressWarnings(as.numeric(model$upper.predict)[1])
    if (isTRUE(model$prediction) && is.finite(pr_lo) && is.finite(pr_hi)) {
      add_row("predict", "Intervalo de predicción", NA_real_, bt(pr_lo), bt(pr_hi), NA_real_)
    }
  }

  df <- data.frame(
    row_type  = vapply(rows_list, `[[`, character(1), "row_type"),
    label     = vapply(rows_list, `[[`, character(1), "label"),
    est       = vapply(rows_list, `[[`, numeric(1), "est"),
    lower     = vapply(rows_list, `[[`, numeric(1), "lower"),
    upper     = vapply(rows_list, `[[`, numeric(1), "upper"),
    weight    = vapply(rows_list, `[[`, numeric(1), "weight"),
    study_idx = vapply(rows_list, `[[`, integer(1), "study_idx"),
    stringsAsFactors = FALSE
  )

  # Top-to-bottom y coordinates (N is header row, N-1..1 are data rows)
  n_data <- nrow(df)
  df$y <- rev(seq_len(n_data))

  # Attach formatted extra columns aligned by study_idx
  if (!is.null(extra_df)) {
    for (cn in names(extra_df)) {
      vals <- rep("", n_data)
      has_idx <- !is.na(df$study_idx)
      vals[has_idx] <- extra_df[[cn]][df$study_idx[has_idx]]
      df[[cn]] <- vals
    }
    extra_cols <- names(extra_df)
  } else {
    extra_cols <- character(0)
  }

  list(
    df = df,
    extra_cols = extra_cols,
    info = info,
    use_common = use_common,
    use_random = use_random
  )
}

.forest_theme_palette <- function(style = "modern") {
  if (identical(style, "minimal")) {
    list(
      zebra_fill    = NA_character_,
      subgroup_fill = "#F3F4F6",
      overall_fill  = "#F9FAFB",
      header_fill   = "#FFFFFF",
      rule_color    = "#111827",
      grid_color    = "#E5E7EB",
      null_color    = "#6B7280",
      text_color    = "#111827",
      muted_color   = "#4B5563",
      diamond_border = "#111827"
    )
  } else {
    list(
      zebra_fill    = NA_character_,
      subgroup_fill = "#EBF3FA",
      overall_fill  = "#EDF7F4",
      header_fill   = "#F1F5F9",
      rule_color    = "#334155",
      grid_color    = "#E2E8F0",
      null_color    = "#64748B",
      text_color    = "#0F172A",
      muted_color   = "#475569",
      diamond_border = "#0F172A"
    )
  }
}

.forest_het_caption <- function(model, use_common, use_random) {
  parts <- character(0)
  if (!is.null(model$I2) && is.finite(model$I2)) {
    parts <- c(parts, sprintf("I\u00b2 = %.1f%%", model$I2 * 100))
  }
  if (!is.null(model$tau2) && is.finite(model$tau2)) {
    parts <- c(parts, sprintf("tau\u00b2 = %.4f", model$tau2))
  }
  if (!is.null(model$Q) && is.finite(model$Q)) {
    df_q <- if (!is.null(model$df.Q)) model$df.Q else NA
    pval_q <- if (!is.null(model$pval.Q) && is.finite(model$pval.Q)) {
      if (model$pval.Q < 0.001) "< 0.001" else sprintf("= %.3f", model$pval.Q)
    } else NA
    q_txt <- if (!is.na(df_q) && !is.na(pval_q)) {
      sprintf("Q = %.2f (gl = %d, p %s)", model$Q, as.integer(df_q), pval_q)
    } else {
      sprintf("Q = %.2f", model$Q)
    }
    parts <- c(parts, q_txt)
  }

  model_lbl <- if (use_common && use_random) {
    "Modelo: Fijo y Aleatorio"
  } else if (use_common) {
    "Modelo: Efectos Fijos"
  } else {
    mt <- if (!is.null(model$method.tau) && model$method.tau != "") paste0(" (", model$method.tau, ")") else ""
    hk <- if (identical(as.character(model$method.random.ci)[1], "HK")) ", IC de Hartung-Knapp" else ""
    paste0("Modelo: Efectos Aleatorios", mt, hk)
  }

  if (length(parts) > 0) {
    paste0(model_lbl, "   |   Heterogeneidad: ", paste(parts, collapse = ", "))
  } else {
    model_lbl
  }
}

#' Build an aesthetic ggplot2 + gtable forest plot
#' @noRd
build_ggplot_forest <- function(model,
                                style = "modern",
                                title = "",
                                sort_by = "original",
                                show_subgroups = TRUE,
                                show_overall_line = TRUE,
                                show_het = TRUE,
                                col.diamond = "#1B9E77",
                                col.square = "#2C7FB8",
                                col.square.lines = "#4A5568",
                                leftcols = NULL) {
  built <- .forest_build_rows(
    model          = model,
    leftcols       = leftcols,
    sort_by        = sort_by,
    show_subgroups = show_subgroups
  )
  df <- built$df
  extra_cols <- built$extra_cols
  info <- built$info
  pal <- .forest_theme_palette(style)
  fs <- .font_scale()

  n_data <- nrow(df)
  y_header <- n_data + 1L
  y_limits <- c(0.35, y_header + 0.65)

  # Identify row bands for shading
  df$bg_fill <- NA_character_
  study_rows <- which(df$row_type == "study")
  if (!is.na(pal$zebra_fill) && length(study_rows) > 0) {
    alt <- study_rows[seq_along(study_rows) %% 2 == 0]
    df$bg_fill[alt] <- pal$zebra_fill
  }
  df$bg_fill[df$row_type == "subgroup_header"] <- pal$subgroup_fill
  df$bg_fill[df$row_type %in% c("overall", "predict")] <- pal$overall_fill

  overall_idx <- which(df$row_type == "overall")
  overall_sep_y <- if (length(overall_idx) > 0) max(df$y[overall_idx]) + 0.5 else NA_real_

  # X limits for center plot
  finite_vals <- c(df$lower, df$upper, df$est)
  finite_vals <- finite_vals[is.finite(finite_vals)]
  if (info$is_log) {
    finite_vals <- finite_vals[finite_vals > 0]
  }
  if (length(finite_vals) == 0) {
    x_lim <- if (info$is_log) c(0.5, 2) else c(-1, 1)
  } else {
    vals_for_range <- finite_vals
    if (!is.na(info$null_val)) vals_for_range <- c(vals_for_range, info$null_val)
    rng <- range(vals_for_range)
    if (info$is_log) {
      log_rng <- log10(rng)
      span <- max(diff(log_rng), 0.25)
      x_lim <- 10^(c(log_rng[1] - 0.08 * span, log_rng[2] + 0.08 * span))
    } else {
      span <- max(diff(rng), 0.2)
      x_lim <- c(rng[1] - 0.08 * span, rng[2] + 0.08 * span)
    }
  }

  bg_df <- df[!is.na(df$bg_fill), , drop = FALSE]
  header_band <- data.frame(ymin = y_header - 0.45, ymax = y_header + 0.45)

  # Base shared layers helper (renders background shading and horizontal rules across panel)
  add_shared_layers <- function(p, xmin_val, xmax_val) {
    p <- p +
      ggplot2::geom_rect(
        data = header_band,
        ggplot2::aes(ymin = ymin, ymax = ymax),
        xmin = xmin_val, xmax = xmax_val,
        fill = pal$header_fill,
        inherit.aes = FALSE
      )
    if (nrow(bg_df) > 0) {
      p <- p +
        ggplot2::geom_rect(
          data = bg_df,
          ggplot2::aes(ymin = y - 0.5, ymax = y + 0.5, fill = bg_fill),
          xmin = xmin_val, xmax = xmax_val,
          inherit.aes = FALSE
        ) +
        ggplot2::scale_fill_identity()
    }
    p <- p +
      ggplot2::geom_hline(yintercept = y_header + 0.45, color = pal$rule_color, linewidth = 0.6) +
      ggplot2::geom_hline(yintercept = y_header - 0.45, color = pal$rule_color, linewidth = 0.6) +
      ggplot2::geom_hline(yintercept = 0.5, color = pal$rule_color, linewidth = 0.5)
    if (!is.na(overall_sep_y)) {
      p <- p + ggplot2::geom_hline(
        yintercept = overall_sep_y,
        color = pal$grid_color,
        linewidth = 0.5
      )
    }
    p
  }

  shared_theme <- function(show_x_axis = FALSE, ml = 3, mr = 3) {
    x_col <- if (show_x_axis) pal$text_color else "transparent"
    tick_col <- if (show_x_axis) pal$rule_color else "transparent"
    line_col <- if (show_x_axis) pal$rule_color else "transparent"
    ggplot2::theme_minimal(base_size = 11 * fs) +
      ggplot2::theme(
        panel.grid       = ggplot2::element_blank(),
        panel.background = ggplot2::element_rect(fill = "white", color = NA),
        plot.background  = ggplot2::element_rect(fill = "white", color = NA),
        axis.title.y     = ggplot2::element_blank(),
        axis.text.y      = ggplot2::element_blank(),
        axis.ticks.y     = ggplot2::element_blank(),
        axis.title.x     = ggplot2::element_text(
          size = 10 * fs, face = "bold", color = x_col,
          margin = ggplot2::margin(t = 6)
        ),
        axis.text.x      = ggplot2::element_text(
          size = 9 * fs, color = x_col,
          margin = ggplot2::margin(t = 3)
        ),
        axis.ticks.x     = ggplot2::element_line(color = tick_col, linewidth = 0.4),
        axis.line.x      = ggplot2::element_line(color = line_col, linewidth = 0.5),
        legend.position  = "none",
        plot.margin      = ggplot2::margin(t = 4, r = mr, b = 4, l = ml)
      )
  }

  # -----------------------------------------------------------------------
  # 1. Left panel: Study labels + selected extra columns
  # -----------------------------------------------------------------------
  all_left_cols <- c("Estudio", extra_cols)
  col_widths <- vapply(seq_along(all_left_cols), function(j) {
    cn <- all_left_cols[j]
    vals <- if (j == 1) df$label else df[[cn]]
    max_len <- max(c(nchar(cn), nchar(vals)), na.rm = TRUE)
    max(max_len, 4L) + if (j == 1) 4 else 3
  }, numeric(1))

  total_left_w <- sum(col_widths)
  x_starts <- c(0, cumsum(col_widths[-length(col_widths)]))

  left_text_rows <- list()
  for (j in seq_along(all_left_cols)) {
    cn <- all_left_cols[j]
    # Header cell
    left_text_rows[[length(left_text_rows) + 1L]] <- data.frame(
      x = x_starts[j] + 0.5,
      y = y_header,
      txt = cn,
      face = "bold",
      color = pal$text_color,
      size = 3.5 * fs,
      stringsAsFactors = FALSE
    )
    # Data cells
    vals <- if (j == 1) df$label else df[[cn]]
    faces <- ifelse(
      j == 1 & df$row_type %in% c("subgroup_header", "subgroup_summary", "overall"),
      "bold",
      "plain"
    )
    # Slight indent for studies when subgroups are shown
    indent <- if (j == 1 && any(df$row_type == "subgroup_header")) {
      ifelse(df$row_type == "study", 1.2, 0.5)
    } else {
      0.5
    }
    cols_txt <- ifelse(df$row_type == "subgroup_header", pal$text_color, pal$text_color)
    left_text_rows[[length(left_text_rows) + 1L]] <- data.frame(
      x = x_starts[j] + indent,
      y = df$y,
      txt = vals,
      face = faces,
      color = cols_txt,
      size = ifelse(df$row_type %in% c("subgroup_header", "overall"), 3.4 * fs, 3.2 * fs),
      stringsAsFactors = FALSE
    )
  }
  left_text_df <- do.call(rbind, left_text_rows)
  left_text_df <- left_text_df[left_text_df$txt != "", , drop = FALSE]

  p_left <- ggplot2::ggplot()
  p_left <- add_shared_layers(p_left, 0, total_left_w) +
    ggplot2::geom_text(
      data = left_text_df,
      ggplot2::aes(x = x, y = y, label = txt, fontface = face, color = color, size = size),
      hjust = 0, vjust = 0.5
    ) +
    ggplot2::scale_color_identity() +
    ggplot2::scale_size_identity() +
    ggplot2::scale_x_continuous(breaks = 0, labels = " ") +
    ggplot2::scale_y_continuous(limits = y_limits, expand = c(0, 0)) +
    ggplot2::coord_cartesian(xlim = c(0, total_left_w), expand = FALSE, clip = "off") +
    ggplot2::labs(x = " ") +
    shared_theme(show_x_axis = FALSE, ml = 4, mr = 0)

  # -----------------------------------------------------------------------
  # 2. Center panel: Forest plot
  # -----------------------------------------------------------------------
  study_df   <- df[df$row_type == "study" & is.finite(df$est), , drop = FALSE]
  diamond_df <- df[df$row_type %in% c("subgroup_summary", "overall") & is.finite(df$est), , drop = FALSE]
  if (info$is_log) {
    study_df <- study_df[study_df$est > 0 & study_df$lower > 0 & study_df$upper > 0, , drop = FALSE]
    diamond_df <- diamond_df[diamond_df$est > 0 & diamond_df$lower > 0 & diamond_df$upper > 0, , drop = FALSE]
  }

  poly_df <- NULL
  if (nrow(diamond_df) > 0) {
    dh <- 0.28
    poly_list <- lapply(seq_len(nrow(diamond_df)), function(i) {
      r <- diamond_df[i, ]
      data.frame(
        id = i,
        x  = c(r$lower, r$est, r$upper, r$est),
        y  = c(r$y, r$y + dh, r$y, r$y - dh),
        fill_col = if (r$row_type == "overall") col.diamond else col.square,
        stringsAsFactors = FALSE
      )
    })
    poly_df <- do.call(rbind, poly_list)
  }

  p_mid <- ggplot2::ggplot()
  p_mid <- add_shared_layers(p_mid, x_lim[1], x_lim[2])

  # Null reference line (solid continuous line at 0 or 1)
  if (!is.na(info$null_val) && info$null_val >= x_lim[1] && info$null_val <= x_lim[2]) {
    p_mid <- p_mid + ggplot2::annotate(
      "segment",
      x = info$null_val, xend = info$null_val,
      y = 0.5, yend = y_header - 0.45,
      linetype = "solid", color = pal$null_color, linewidth = 0.75
    )
  }

  # Optional vertical dotted line at overall pooled estimate
  if (isTRUE(show_overall_line) && length(overall_idx) > 0) {
    ov_line_x <- df$est[utils::tail(overall_idx, 1)]
    if (is.finite(ov_line_x) && (!info$is_log || ov_line_x > 0)) {
      p_mid <- p_mid + ggplot2::annotate(
        "segment",
        x = ov_line_x, xend = ov_line_x,
        y = 0.5, yend = y_header - 0.45,
        linetype = "dotted", color = col.diamond, linewidth = 0.9
      )
    }
  }

  # Study CI lines and weighted squares
  if (nrow(study_df) > 0) {
    p_mid <- p_mid +
      ggplot2::geom_segment(
        data = study_df,
        ggplot2::aes(x = lower, xend = upper, y = y, yend = y),
        color = col.square.lines,
        linewidth = 0.75,
        lineend = "round"
      ) +
      ggplot2::geom_point(
        data = study_df,
        ggplot2::aes(x = est, y = y, size = weight),
        shape = 15,
        color = col.square
      ) +
      ggplot2::scale_size_continuous(range = c(2.4, 5.8))
  }

  # Subgroup & overall diamonds
  if (!is.null(poly_df) && nrow(poly_df) > 0) {
    p_mid <- p_mid +
      ggplot2::geom_polygon(
        data = poly_df[poly_df$fill_col == col.square, , drop = FALSE],
        ggplot2::aes(x = x, y = y, group = id),
        fill = col.square,
        color = pal$diamond_border,
        alpha = 0.85,
        linewidth = 0.45
      ) +
      ggplot2::geom_polygon(
        data = poly_df[poly_df$fill_col == col.diamond, , drop = FALSE],
        ggplot2::aes(x = x, y = y, group = id),
        fill = col.diamond,
        color = pal$diamond_border,
        linewidth = 0.55
      )
  }

  # Intervalo de prediccion: barra horizontal bajo el diamante global
  pred_df <- df[df$row_type == "predict" & is.finite(df$lower) & is.finite(df$upper), , drop = FALSE]
  if (info$is_log) pred_df <- pred_df[pred_df$lower > 0 & pred_df$upper > 0, , drop = FALSE]
  if (nrow(pred_df) > 0) {
    p_mid <- p_mid + ggplot2::geom_rect(
      data = pred_df,
      ggplot2::aes(xmin = lower, xmax = upper, ymin = y - 0.13, ymax = y + 0.13),
      fill = col.diamond, color = col.diamond, alpha = 0.35, linewidth = 0.4
    )
  }

  # Header label on center panel
  mid_header_x <- if (info$is_log) sqrt(x_lim[1] * x_lim[2]) else mean(x_lim)
  p_mid <- p_mid +
    ggplot2::annotate(
      "text",
      x = mid_header_x, y = y_header,
      label = "Forest Plot (IC 95%)",
      fontface = "bold", size = 3.5 * fs, color = pal$text_color
    )

  if (info$is_log) {
    p_mid <- p_mid + ggplot2::scale_x_log10()
  } else {
    p_mid <- p_mid + ggplot2::scale_x_continuous()
  }

  p_mid <- p_mid +
    ggplot2::scale_y_continuous(limits = y_limits, expand = c(0, 0)) +
    ggplot2::coord_cartesian(xlim = x_lim, expand = FALSE) +
    ggplot2::labs(x = info$axis_label) +
    shared_theme(show_x_axis = TRUE, ml = 0, mr = 0)

  # -----------------------------------------------------------------------
  # 3. Right panel: Estimate [95% CI] and Weight (%)
  # -----------------------------------------------------------------------
  dig <- if (info$sm %in% c("PRAW", "PLOGIT", "PFT", "PAS", "PLN")) 3 else 2
  fmt3 <- paste0("%.", dig, "f [%.", dig, "f; %.", dig, "f]")
  fmt2 <- paste0("[%.", dig, "f; %.", dig, "f]")
  ci_str <- ifelse(
    is.finite(df$est),
    sprintf(fmt3, df$est, df$lower, df$upper),
    ifelse(df$row_type == "predict" & is.finite(df$lower),
           sprintf(fmt2, df$lower, df$upper), "")
  )
  w_str <- ifelse(
    is.finite(df$weight),
    sprintf("%.1f%%", df$weight),
    ""
  )

  right_w <- 28
  right_text_df <- rbind(
    data.frame(
      x = 18.5, y = y_header, txt = "Efecto [IC 95%]",
      face = "bold", color = pal$text_color, size = 3.5 * fs, stringsAsFactors = FALSE
    ),
    data.frame(
      x = 27.2, y = y_header, txt = "Peso",
      face = "bold", color = pal$text_color, size = 3.5 * fs, stringsAsFactors = FALSE
    ),
    data.frame(
      x = 18.5, y = df$y, txt = ci_str,
      face = ifelse(df$row_type %in% c("subgroup_summary", "overall"), "bold", "plain"),
      color = pal$text_color,
      size = ifelse(df$row_type == "overall", 3.3 * fs, 3.15 * fs),
      stringsAsFactors = FALSE
    ),
    data.frame(
      x = 27.2, y = df$y, txt = w_str,
      face = ifelse(df$row_type %in% c("subgroup_summary", "overall"), "bold", "plain"),
      color = pal$muted_color,
      size = ifelse(df$row_type == "overall", 3.3 * fs, 3.15 * fs),
      stringsAsFactors = FALSE
    )
  )
  right_text_df <- right_text_df[right_text_df$txt != "", , drop = FALSE]

  p_right <- ggplot2::ggplot()
  p_right <- add_shared_layers(p_right, 0, right_w) +
    ggplot2::geom_text(
      data = right_text_df,
      ggplot2::aes(x = x, y = y, label = txt, fontface = face, color = color, size = size),
      hjust = 1, vjust = 0.5
    ) +
    ggplot2::scale_color_identity() +
    ggplot2::scale_size_identity() +
    ggplot2::scale_x_continuous(breaks = 0, labels = " ") +
    ggplot2::scale_y_continuous(limits = y_limits, expand = c(0, 0)) +
    ggplot2::coord_cartesian(xlim = c(0, right_w), expand = FALSE, clip = "off") +
    ggplot2::labs(x = " ") +
    shared_theme(show_x_axis = FALSE, ml = 0, mr = 4)

  # -----------------------------------------------------------------------
  # 4. Combine panels with gtable and add optional title & heterogeneity footer
  # -----------------------------------------------------------------------
  g_left  <- ggplot2::ggplotGrob(p_left)
  g_mid   <- ggplot2::ggplotGrob(p_mid)
  g_right <- ggplot2::ggplotGrob(p_right)

  if (length(g_left$heights) == length(g_mid$heights) &&
      length(g_mid$heights) == length(g_right$heights)) {
    max_h <- grid::unit.pmax(g_left$heights, g_mid$heights, g_right$heights)
    g_left$heights  <- max_h
    g_mid$heights   <- max_h
    g_right$heights <- max_h
  }

  left_rel <- max(2.4, min(6.5 * fs, total_left_w * 0.085 * fs))
  combined <- gtable::gtable(
    widths  = grid::unit(c(left_rel, 3.6, 2.3 * fs), "null"),
    heights = grid::unit(1, "null")
  )
  combined <- gtable::gtable_add_grob(combined, g_left,  t = 1, l = 1, clip = "off", name = "forest-left")
  combined <- gtable::gtable_add_grob(combined, g_mid,   t = 1, l = 2, clip = "off", name = "forest-mid")
  combined <- gtable::gtable_add_grob(combined, g_right, t = 1, l = 3, clip = "off", name = "forest-right")

  if (!is.null(title) && nzchar(trimws(title))) {
    title_grob <- grid::textGrob(
      trimws(title),
      x = grid::unit(0.02, "npc"),
      hjust = 0,
      gp = grid::gpar(fontsize = 14 * fs, fontface = "bold", col = pal$text_color)
    )
    combined <- gtable::gtable_add_rows(combined, heights = grid::unit(1.8 * fs, "lines"), pos = 0)
    combined <- gtable::gtable_add_grob(
      combined, title_grob,
      t = 1, b = 1, l = 1, r = ncol(combined),
      name = "forest-title"
    )
  }

  if (isTRUE(show_het)) {
    het_txt <- .forest_het_caption(model, built$use_common, built$use_random)
    het_grob <- grid::textGrob(
      het_txt,
      x = grid::unit(0.02, "npc"),
      hjust = 0,
      gp = grid::gpar(fontsize = 9.5 * fs, col = pal$muted_color)
    )
    combined <- gtable::gtable_add_rows(combined, heights = grid::unit(1.6 * fs, "lines"), pos = -1)
    combined <- gtable::gtable_add_grob(
      combined, het_grob,
      t = nrow(combined), b = nrow(combined), l = 1, r = ncol(combined),
      name = "forest-het"
    )
  }

  combined
}

# -------------------------------------------------------------------------
# Generate forest plot (core wrapper) - supports ggplot2 & meta layouts
# -------------------------------------------------------------------------
#' Generate forest plot (core wrapper)
#' @noRd
generate_forest_plot <- function(model,
                                 col.diamond = "#1B9E77",
                                 col.square = "#2C7FB8",
                                 col.square.lines = "#4A5568",
                                 leftcols = NULL,
                                 style = "modern",
                                 title = "",
                                 sort_by = "original",
                                 show_subgroups = TRUE,
                                 show_overall_line = TRUE,
                                 show_het = TRUE) {
  if (style %in% c("modern", "minimal")) {
    g <- build_ggplot_forest(
      model             = model,
      style             = style,
      title             = title,
      sort_by           = sort_by,
      show_subgroups    = show_subgroups,
      show_overall_line = show_overall_line,
      show_het          = show_het,
      col.diamond       = col.diamond,
      col.square        = col.square,
      col.square.lines  = col.square.lines,
      leftcols          = leftcols
    )
    grid::grid.newpage()
    grid::grid.draw(g)
    return(invisible(g))
  }

  # Classic meta::forest layouts ("revman", "jama", "standard")
  main_title <- if (!is.null(title) && nzchar(trimws(title))) trimws(title) else NULL
  if (style == "standard") {
    if (!is.null(leftcols) && length(leftcols) > 0) {
      meta::forest(
        model,
        col.diamond      = col.diamond,
        col.square       = col.square,
        col.square.lines = col.square.lines,
        leftcols         = leftcols,
        main             = main_title,
        fontsize         = 12 * .font_scale()
      )
    } else {
      meta::forest(
        model,
        col.diamond      = col.diamond,
        col.square       = col.square,
        col.square.lines = col.square.lines,
        main             = main_title,
        fontsize         = 12 * .font_scale()
      )
    }
  } else {
    layout_arg <- switch(
      style,
      "revman" = "RevMan5",
      "jama"   = "JAMA",
      "meta"
    )
    meta::forest(
      model,
      layout           = layout_arg,
      col.diamond      = col.diamond,
      col.square       = col.square,
      col.square.lines = col.square.lines,
      main             = main_title,
      fontsize         = 12 * .font_scale()
    )
  }
}

# -------------------------------------------------------------------------
# Save forest plot as PNG
# -------------------------------------------------------------------------
save_forest_plot_png <- function(model,
                                 file_name,
                                 studies_per_inch = 3.5,
                                 min_height = 6,
                                 max_height = 70,
                                 width_inches = 13,
                                 res = 300,
                                 col.diamond = "#1B9E77",
                                 col.square = "#2C7FB8",
                                 col.square.lines = "#4A5568",
                                 leftcols = NULL,
                                 style = "modern",
                                 title = "",
                                 sort_by = "original",
                                 show_subgroups = TRUE,
                                 show_overall_line = TRUE,
                                 show_het = TRUE) {
  sub_vec <- if (!is.null(model$subgroup)) model$subgroup else model$byvar
  total_rows <- length(model$studlab) + 4
  if (!is.null(sub_vec)) {
    total_rows <- total_rows + length(unique(sub_vec)) * 2
  }
  height_inches <- min(max(total_rows * .font_scale() / studies_per_inch, min_height), max_height)

  grDevices::png(
    file   = file_name,
    width  = width_inches,
    height = height_inches,
    units  = "in",
    res    = res
  )
  on.exit(grDevices::dev.off(), add = TRUE)
  generate_forest_plot(
    model             = model,
    col.diamond       = col.diamond,
    col.square        = col.square,
    col.square.lines  = col.square.lines,
    leftcols          = leftcols,
    style             = style,
    title             = title,
    sort_by           = sort_by,
    show_subgroups    = show_subgroups,
    show_overall_line = show_overall_line,
    show_het          = show_het
  )
}

# -------------------------------------------------------------------------
# Save forest plot as PDF
# -------------------------------------------------------------------------
save_forest_plot_pdf <- function(model,
                                 file_name,
                                 col.diamond = "#1B9E77",
                                 col.square = "#2C7FB8",
                                 col.square.lines = "#4A5568",
                                 leftcols = NULL,
                                 style = "modern",
                                 title = "",
                                 sort_by = "original",
                                 show_subgroups = TRUE,
                                 show_overall_line = TRUE,
                                 show_het = TRUE) {
  while (dev.cur() > 1) dev.off()
  sub_vec <- if (!is.null(model$subgroup)) model$subgroup else model$byvar
  total_rows <- length(model$studlab) + 4
  if (!is.null(sub_vec)) {
    total_rows <- total_rows + length(unique(sub_vec)) * 2
  }
  height_inches <- max(6.5, total_rows * 0.30 * .font_scale() + 1.5)

  grDevices::pdf(file_name, width = 13, height = height_inches)
  on.exit(grDevices::dev.off(), add = TRUE)
  generate_forest_plot(
    model             = model,
    col.diamond       = col.diamond,
    col.square        = col.square,
    col.square.lines  = col.square.lines,
    leftcols          = leftcols,
    style             = style,
    title             = title,
    sort_by           = sort_by,
    show_subgroups    = show_subgroups,
    show_overall_line = show_overall_line,
    show_het          = show_het
  )
}

# -------------------------------------------------------------------------
# Save forest plot as SVG (vector format for editing)
# -------------------------------------------------------------------------
save_forest_plot_svg <- function(model,
                                 file_name,
                                 col.diamond = "#1B9E77",
                                 col.square = "#2C7FB8",
                                 col.square.lines = "#4A5568",
                                 leftcols = NULL,
                                 style = "modern",
                                 title = "",
                                 sort_by = "original",
                                 show_subgroups = TRUE,
                                 show_overall_line = TRUE,
                                 show_het = TRUE) {
  sub_vec <- if (!is.null(model$subgroup)) model$subgroup else model$byvar
  total_rows <- length(model$studlab) + 4
  if (!is.null(sub_vec)) {
    total_rows <- total_rows + length(unique(sub_vec)) * 2
  }
  height_inches <- max(6.5, total_rows * 0.30 * .font_scale() + 1.5)

  grDevices::svg(file_name, width = 13, height = height_inches)
  on.exit(grDevices::dev.off(), add = TRUE)
  generate_forest_plot(
    model             = model,
    col.diamond       = col.diamond,
    col.square        = col.square,
    col.square.lines  = col.square.lines,
    leftcols          = leftcols,
    style             = style,
    title             = title,
    sort_by           = sort_by,
    show_subgroups    = show_subgroups,
    show_overall_line = show_overall_line,
    show_het          = show_het
  )
}

# -------------------------------------------------------------------------
# Save funnel plot as PNG
# -------------------------------------------------------------------------
save_funnel_plot_png <- function(model,
                                 file_name,
                                 show_studlab = TRUE) {
  grDevices::png(
    file   = file_name,
    width  = 9,
    height = 9,
    units  = "in",
    res    = 300
  )
  graphics::par(mar = c(4, 4, 2, 1), cex = .font_scale())
  meta::funnel(model, studlab = show_studlab)
  grDevices::dev.off()
}

# -------------------------------------------------------------------------
# Save Baujat plot as PNG
# -------------------------------------------------------------------------
save_baujat_plot_png <- function(model,
                                 file_name,
                                 show_studlab = TRUE) {
  grDevices::png(
    file   = file_name,
    width  = 9,
    height = 9,
    units  = "in",
    res    = 300
  )
  graphics::par(mar = c(4, 4, 2, 1), cex = .font_scale())
  meta::baujat(model, studlab = show_studlab)
  grDevices::dev.off()
}
