#' utils
#'
#' @description A collection of helper functions for the MetaStat app.
#' @return Various utilities (no direct return value).
#' @noRd
#' @importFrom grDevices dev.cur dev.off pdf
NULL

# -------------------------------------------------------------------------
# Helper: find column names that satisfy a filter function
# -------------------------------------------------------------------------
find_vars <- function(data, filter) {
  names(data)[vapply(data, filter, logical(1))]
}

# -------------------------------------------------------------------------
# Extract key model metrics for comparison table
# -------------------------------------------------------------------------
extract_model_metrics <- function(model) {
  # If model is a reactive (function/closure), evaluate it
  if (is.function(model)) {
    tryCatch({
      model <- model()
    }, error = function(e) {
      warning("extract_model_metrics: unable to evaluate reactive model: ", e$message)
    })
  }

  # Initialize result list with NA defaults
  res <- list(
    I2 = if (!is.null(model$I2)) model$I2 else NA,
    tau2 = if (!is.null(model$tau2)) model$tau2 else NA,
    Estimate = NA,
    SE = NA,
    p.value = NA
  )

  # Fixed‑effects model (old "comb.fixed" flag)
  if (!is.null(model$comb.fixed) && model$comb.fixed) {
    res$Estimate <- if (!is.null(model$TE.fixed)) model$TE.fixed else NA
    res$SE <- if (!is.null(model$seTE.fixed)) model$seTE.fixed else NA
    res$p.value <- if (!is.null(model$pval.fixed)) model$pval.fixed else NA
  } else {
    # Random‑effects fallback
    res$Estimate <- if (!is.null(model$TE.random)) model$TE.random else NA
    res$SE <- if (!is.null(model$seTE.random)) model$seTE.random else NA
    res$p.value <- if (!is.null(model$pval.random)) model$pval.random else NA
  }

  # Return a single‑row data.frame for easy rbind
  as.data.frame(res, stringsAsFactors = FALSE)
}

# -------------------------------------------------------------------------
# Save forest plot as PNG (with optional colour customisation and column selection)
# -------------------------------------------------------------------------
save_forest_plot_png <- function(model,
                                 file_name,
                                 studies_per_inch = 4,
                                 min_height = 10,
                                 max_height = 70,
                                 width_inches = 12,
                                 res = 300,
                                 col.diamond = "blue",
                                 col.square = "black",
                                 col.square.lines = "black",
                                 leftcols = NULL) {
  # ---- calculate required height ------------------------------------------------
  estimate_total_rows <- function(model) {
    total_rows <- length(model$studlab)
    if (!is.null(model$byvar)) {
      total_rows <- total_rows + length(unique(model$byvar)) * 3
    }
    total_rows
  }

  total_rows   <- estimate_total_rows(model)
  height_inches <- min(max(total_rows / studies_per_inch, min_height), max_height)
  # ---- generate PNG -------------------------------------------------------------
  grDevices::png(
    file   = file_name,
    width  = width_inches,
    height = height_inches,
    units  = "in",
    res    = res
  )
  graphics::par(mar = c(2, 2, 2, 2))
  generate_forest_plot(
    model,
    col.diamond      = col.diamond,
    col.square       = col.square,
    col.square.lines = col.square.lines,
    leftcols         = leftcols
  )
  grDevices::dev.off()
}

# -------------------------------------------------------------------------
# Save funnel plot as PNG
# -------------------------------------------------------------------------
save_funnel_plot_png <- function(model,
                                 file_name,
                                 show_studlab = TRUE) {
  grDevices::png(
    file   = file_name,
    width  = 15,
    height = 15,
    units  = "in",
    res    = 300
  )
  graphics::par(mar = c(4, 4, 2, 1))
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
    width  = 15,
    height = 15,
    units  = "in",
    res    = 300
  )
  graphics::par(mar = c(4, 4, 2, 1))
  meta::baujat(model, studlab = show_studlab)
  grDevices::dev.off()
}

# -------------------------------------------------------------------------
# Save forest plot as PDF (single page, height adapted to number of rows)
# -------------------------------------------------------------------------
save_forest_plot_pdf <- function(model,
                                 file_name,
                                 col.diamond = "blue",
                                 col.square = "black",
                                 col.square.lines = "black",
                                 leftcols = NULL) {
  # Close any open graphics devices
  while (dev.cur() > 1) dev.off()
  # Number of studies determines height
  total_studies <- length(model$studlab)
  height_inches <- max(8.27, total_studies * 0.25 + 1) # minimum A4 height
  grDevices::pdf(file_name, width = 11.69, height = height_inches)
  meta::forest(
    model,
    leftcols          = leftcols,
    col.diamond       = col.diamond,
    col.square        = col.square,
    col.square.lines  = col.square.lines,
    bylab             = "",
    comb.fixed        = TRUE,
    comb.random       = FALSE,
    print.I2          = TRUE,
    print.tau2        = FALSE
  )
  grDevices::dev.off()
}

# -------------------------------------------------------------------------
# Generate forest plot (core wrapper) – colour & column arguments are exposed
# -------------------------------------------------------------------------
#' Generate forest plot (core wrapper) – colour & column arguments are exposed
#' @noRd
generate_forest_plot <- function(model,
                                 col.diamond = "blue",
                                 col.square = "black",
                                 col.square.lines = "black",
                                 leftcols = NULL) {
  meta::forest(
    model,
    col.diamond      = col.diamond,
    col.square       = col.square,
    col.square.lines = col.square.lines,
    leftcols         = leftcols
  )
}
