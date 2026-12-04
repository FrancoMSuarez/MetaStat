# =========================================================================
# Funnel plot y gráfico de Baujat
# -------------------------------------------------------------------------
# Estilos "modern" y "minimal" con ggplot2 (misma estética que el forest
# plot) y estilo "classic" con meta::funnel() / meta::baujat().
# El tamaño de letra sigue a .font_scale() (definida en fct_utils.R).
# =========================================================================

# Efecto combinado que usa el modelo (aleatorio si es el único pedido)
.bias_center <- function(model) {
  use_random <- isTRUE(model$random) && !isTRUE(model$common)
  te <- if (use_random) model$TE.random else model$TE.common
  if (is.null(te)) te <- model$TE.fixed
  list(te = as.numeric(te)[1], pooled = if (use_random) "random" else "common")
}

# Prueba de Egger: devuelve el texto para el pie del gráfico
.egger_caption <- function(model) {
  k <- sum(is.finite(model$TE) & is.finite(model$seTE))
  if (k < 10) {
    return(sprintf("Prueba de Egger: requiere al menos 10 estudios (k = %d)", k))
  }
  res <- tryCatch(
    suppressWarnings(meta::metabias(model, method.bias = "Egger")),
    error = function(e) NULL
  )
  if (is.null(res) || is.null(res$pval)) {
    return("Prueba de Egger: no se pudo calcular para este modelo")
  }
  est <- suppressWarnings(as.numeric(res$estimate[1]))
  pv  <- as.numeric(res$pval[1])
  sprintf(
    "Prueba de Egger: sesgo = %s, p = %s",
    if (is.finite(est)) formatC(est, format = "f", digits = 3) else "NA",
    if (pv < 0.001) "< 0.001" else formatC(pv, format = "f", digits = 3)
  )
}

# Tema común a ambos gráficos
.bias_theme <- function(style, pal) {
  fs <- .font_scale()
  base <- if (identical(style, "minimal")) {
    ggplot2::theme_classic(base_size = 12 * fs)
  } else {
    ggplot2::theme_minimal(base_size = 12 * fs)
  }
  base +
    ggplot2::theme(
      plot.title    = ggplot2::element_text(face = "bold", size = 14 * fs, color = pal$text_color),
      plot.caption  = ggplot2::element_text(hjust = 0, size = 10 * fs, color = pal$muted_color),
      axis.title    = ggplot2::element_text(face = "bold", color = pal$text_color),
      axis.text     = ggplot2::element_text(color = pal$text_color),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = if (identical(style, "minimal")) ggplot2::element_blank()
                         else ggplot2::element_line(color = pal$grid_color),
      legend.position = "bottom",
      plot.margin   = ggplot2::margin(t = 10, r = 15, b = 10, l = 10)
    )
}

# Escala del eje X: para cocientes se grafica en ln y se rotula en escala original
.bias_x_scale <- function(info) {
  if (isTRUE(info$is_log)) {
    nice <- c(0.01, 0.02, 0.05, 0.1, 0.2, 0.25, 0.5, 1, 2, 4, 5, 10, 20, 50, 100)
    ggplot2::scale_x_continuous(
      breaks = function(lims) {
        b <- log(nice[log(nice) >= lims[1] & log(nice) <= lims[2]])
        if (length(b) > 7) b <- b[seq(1, length(b), by = 2)]
        b
      },
      labels = function(b) formatC(exp(b), format = "fg", digits = 2)
    )
  } else {
    ggplot2::scale_x_continuous()
  }
}

# -------------------------------------------------------------------------
# Funnel plot
# -------------------------------------------------------------------------
#' Construye el funnel plot con ggplot2
#' @noRd
build_ggplot_funnel <- function(model,
                                style = "modern",
                                title = "",
                                show_studlab = FALSE,
                                show_ci = TRUE,
                                show_center = TRUE,
                                contour = FALSE,
                                show_egger = TRUE,
                                col_points = "#2C7FB8",
                                col_lines = "#1B9E77") {
  fs   <- .font_scale()
  pal  <- .forest_theme_palette(style)
  info <- .forest_effect_info(model)
  ctr  <- .bias_center(model)

  df <- data.frame(
    TE = as.numeric(model$TE),
    se = as.numeric(model$seTE),
    studlab = as.character(model$studlab),
    stringsAsFactors = FALSE
  )
  df <- df[is.finite(df$TE) & is.finite(df$se), , drop = FALSE]
  shiny::req(nrow(df) > 0)

  se_max <- max(df$se) * 1.05
  se_grid <- seq(0, se_max, length.out = 100)
  ref <- if (isTRUE(info$is_log)) 0 else info$null_val   # en ln, el 1 es 0

  p <- ggplot2::ggplot()

  # Regiones de significación (funnel con contornos), centradas en el valor nulo
  if (isTRUE(contour) && is.finite(ref)) {
    bands <- list(
      list(z1 = stats::qnorm(0.975), z2 = stats::qnorm(0.995), fill = "#D1D5DB", lab = "0.01 < p < 0.05"),
      list(z1 = stats::qnorm(0.95),  z2 = stats::qnorm(0.975), fill = "#E5E7EB", lab = "0.05 < p < 0.10"),
      list(z1 = 0,                   z2 = stats::qnorm(0.95),  fill = "#FFFFFF", lab = "p > 0.10")
    )
    poly <- do.call(rbind, lapply(bands, function(b) {
      side <- function(sgn) data.frame(
        x = c(ref + sgn * b$z1 * se_grid, rev(ref + sgn * b$z2 * se_grid)),
        y = c(se_grid, rev(se_grid))
      )
      rbind(
        cbind(side(1),  grp = paste(b$lab, "+"), region = b$lab),
        cbind(side(-1), grp = paste(b$lab, "-"), region = b$lab)
      )
    }))
    # Fondo gris oscuro (p < 0.01) detras de las bandas
    x_rng <- range(c(df$TE, ref + c(-1, 1) * stats::qnorm(0.995) * se_max))
    p <- p +
      ggplot2::geom_rect(
        data = data.frame(xmin = x_rng[1], xmax = x_rng[2], ymin = 0, ymax = se_max, region = "p < 0.01"),
        ggplot2::aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = region),
        alpha = 0.9
      ) +
      ggplot2::geom_polygon(
        data = poly,
        ggplot2::aes(x = x, y = y, group = grp, fill = region),
        color = NA, alpha = 0.9
      ) +
      ggplot2::scale_fill_manual(
        name = "Significación",
        values = c("p > 0.10" = "#FFFFFF", "0.05 < p < 0.10" = "#E5E7EB",
                   "0.01 < p < 0.05" = "#D1D5DB", "p < 0.01" = "#9CA3AF"),
        breaks = c("p > 0.10", "0.05 < p < 0.10", "0.01 < p < 0.05", "p < 0.01")
      ) +
      ggplot2::geom_vline(xintercept = ref, color = pal$null_color, linewidth = 0.6)
  }

  # Embudo de pseudo-IC 95% alrededor del efecto combinado
  if (isTRUE(show_ci) && is.finite(ctr$te)) {
    tri <- data.frame(
      x = c(ctr$te - 1.96 * se_max, ctr$te, ctr$te + 1.96 * se_max),
      y = c(se_max, 0, se_max)
    )
    p <- p + ggplot2::geom_path(
      data = tri, ggplot2::aes(x = x, y = y),
      linetype = "dashed", color = col_lines, linewidth = 0.7
    )
  }
  if (isTRUE(show_center) && is.finite(ctr$te)) {
    p <- p + ggplot2::geom_segment(
      ggplot2::aes(x = ctr$te, xend = ctr$te, y = 0, yend = se_max),
      color = col_lines, linewidth = 0.8
    )
  }

  p <- p +
    ggplot2::geom_point(
      data = df, ggplot2::aes(x = TE, y = se),
      shape = 21, size = 3.2 * fs, fill = col_points, color = "white", stroke = 0.6, alpha = 0.9
    )

  if (isTRUE(show_studlab)) {
    p <- p + ggplot2::geom_text(
      data = df, ggplot2::aes(x = TE, y = se, label = studlab),
      size = 3 * fs, hjust = -0.12, vjust = 0.5, color = pal$text_color
    )
  }

  caption <- if (isTRUE(show_egger)) .egger_caption(model) else NULL
  model_lbl <- if (ctr$pooled == "random") "efectos aleatorios" else "efectos fijos"

  p +
    ggplot2::scale_y_reverse(expand = ggplot2::expansion(mult = c(0.02, 0.03))) +
    .bias_x_scale(info) +
    ggplot2::labs(
      title = if (nzchar(trimws(title))) trimws(title) else NULL,
      subtitle = if (isTRUE(show_ci)) sprintf("Línea continua: efecto combinado (%s). Líneas punteadas: IC 95%% esperado.", model_lbl) else NULL,
      x = info$axis_label,
      y = "Error estándar",
      caption = caption
    ) +
    .bias_theme(style, pal) +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::theme(
      plot.subtitle = ggplot2::element_text(size = 10 * fs, color = pal$muted_color),
      plot.margin = ggplot2::margin(t = 10, r = if (isTRUE(show_studlab)) 110 * fs else 15, b = 10, l = 10)
    )
}

#' Dibuja el funnel plot (ggplot2 o meta::funnel)
#' @noRd
draw_funnel_plot <- function(model, style = "modern", title = "", show_studlab = FALSE,
                             show_ci = TRUE, show_center = TRUE, contour = FALSE,
                             show_egger = TRUE, col_points = "#2C7FB8", col_lines = "#1B9E77") {
  if (style %in% c("modern", "minimal")) {
    p <- build_ggplot_funnel(model, style, title, show_studlab, show_ci, show_center,
                             contour, show_egger, col_points, col_lines)
    print(p)
    return(invisible(p))
  }
  # Estilo clásico de meta
  graphics::par(mar = c(5, 5, 3, 1), cex = .font_scale())
  args <- list(
    model,
    studlab = show_studlab,
    col = "black",
    bg = col_points,
    main = if (nzchar(trimws(title))) trimws(title) else NULL
  )
  if (isTRUE(contour)) {
    args$contour.levels <- c(0.90, 0.95, 0.99)
    args$col.contour <- c("#E5E7EB", "#D1D5DB", "#9CA3AF")
  }
  do.call(meta::funnel, args)
  if (isTRUE(contour)) {
    graphics::legend("topright", inset = 0.01, bty = "n", cex = 0.85,
                     fill = c("#E5E7EB", "#D1D5DB", "#9CA3AF"),
                     legend = c("0.05 < p < 0.10", "0.01 < p < 0.05", "p < 0.01"))
  }
  if (isTRUE(show_egger)) {
    graphics::mtext(.egger_caption(model), side = 1, line = 3.8, adj = 0, cex = 0.8)
  }
  invisible(NULL)
}

# -------------------------------------------------------------------------
# Gráfico de Baujat
# -------------------------------------------------------------------------

# Valores x (aporte a Q) e y (influencia) calculados por meta::baujat()
.baujat_data <- function(model) {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  res <- meta::baujat(model)
  res <- res[is.finite(res$x) & is.finite(res$y), , drop = FALSE]
  res$studlab <- as.character(res$studlab)
  res
}

#' Construye el gráfico de Baujat con ggplot2
#' @noRd
build_ggplot_baujat <- function(model,
                                style = "modern",
                                title = "",
                                label_mode = "top5",
                                show_ref = TRUE,
                                col_points = "#2C7FB8",
                                col_highlight = "#D95F02") {
  fs  <- .font_scale()
  pal <- .forest_theme_palette(style)
  df  <- .baujat_data(model)
  shiny::req(nrow(df) > 0)

  # Influencia combinada: distancia al origen en ambos ejes reescalados
  score <- df$x / max(df$x, 1e-12) + df$y / max(df$y, 1e-12)
  top_n <- min(5, nrow(df))
  df$destacado <- rank(-score, ties.method = "first") <= top_n

  df$etiqueta <- switch(
    label_mode,
    all  = df$studlab,
    top5 = ifelse(df$destacado, df$studlab, ""),
    ""
  )

  p <- ggplot2::ggplot(df, ggplot2::aes(x = x, y = y))

  if (isTRUE(show_ref)) {
    p <- p +
      ggplot2::geom_vline(xintercept = stats::median(df$x), linetype = "dotted", color = pal$null_color) +
      ggplot2::geom_hline(yintercept = stats::median(df$y), linetype = "dotted", color = pal$null_color)
  }

  p <- p +
    ggplot2::geom_point(
      ggplot2::aes(fill = destacado),
      shape = 21, size = 3.4 * fs, color = "white", stroke = 0.6, alpha = 0.95
    ) +
    ggplot2::scale_fill_manual(
      values = c(`FALSE` = col_points, `TRUE` = col_highlight),
      guide = "none"
    )

  if (any(nzchar(df$etiqueta))) {
    p <- p + ggplot2::geom_text(
      data = df[nzchar(df$etiqueta), , drop = FALSE],
      ggplot2::aes(label = etiqueta),
      size = 3 * fs, hjust = -0.12, vjust = -0.4, color = pal$text_color
    )
  }

  ctr <- .bias_center(model)
  p +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = c(0.03, 0.18))) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0.03, 0.10))) +
    ggplot2::labs(
      title = if (nzchar(trimws(title))) trimws(title) else NULL,
      x = "Contribución a la heterogeneidad (Q)",
      y = "Influencia sobre el efecto combinado",
      caption = sprintf(
        "Arriba a la derecha: estudios más influyentes (en color, los %d de mayor influencia).\nModelo de %s.%s",
        top_n,
        if (ctr$pooled == "random") "efectos aleatorios" else "efectos fijos",
        if (isTRUE(show_ref)) " Líneas punteadas: medianas." else ""
      )
    ) +
    .bias_theme(style, pal) +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::theme(
      plot.margin = ggplot2::margin(t = 10, r = if (label_mode != "none") 110 * fs else 15, b = 10, l = 10)
    )
}

#' Dibuja el gráfico de Baujat (ggplot2 o meta::baujat)
#' @noRd
draw_baujat_plot <- function(model, style = "modern", title = "", label_mode = "top5",
                             show_ref = TRUE, col_points = "#2C7FB8", col_highlight = "#D95F02") {
  if (style %in% c("modern", "minimal")) {
    p <- build_ggplot_baujat(model, style, title, label_mode, show_ref, col_points, col_highlight)
    print(p)
    return(invisible(p))
  }
  graphics::par(mar = c(5, 5, 3, 1), cex = .font_scale())
  meta::baujat(
    model,
    studlab = label_mode != "none",
    bg = col_points,
    main = if (nzchar(trimws(title))) trimws(title) else NULL
  )
  invisible(NULL)
}

# -------------------------------------------------------------------------
# Exportar (PNG 300 dpi, PDF y SVG vectoriales)
# -------------------------------------------------------------------------
#' Guarda un gráfico dibujado por draw_fun en PNG, PDF o SVG
#' @noRd
save_bias_plot <- function(draw_fun, file_name, type = c("png", "pdf", "svg"),
                           width = 9, height = 7.5) {
  type <- match.arg(type)
  switch(
    type,
    png = grDevices::png(file_name, width = width, height = height, units = "in", res = 300),
    pdf = grDevices::pdf(file_name, width = width, height = height),
    svg = grDevices::svg(file_name, width = width, height = height)
  )
  on.exit(grDevices::dev.off(), add = TRUE)
  draw_fun()
  invisible(file_name)
}
