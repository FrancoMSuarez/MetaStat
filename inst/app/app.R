# app.R

# if (!requireNamespace("devtools", quietly = TRUE)) {
#   install.packages("devtools")
# }
if (!requireNamespace("MetaStat", quietly = TRUE)) {
  stop("The MetaStat package is not installed. Please install it before running the app.")
}

#devtools::install_github("FrancoMSuarez/MetaStats")
pak::pkg_install("FrancoMSuarez/MetaStat")

pkgload::load_all(export_all = FALSE, helpers = FALSE, attach_testthat = FALSE)


options( "golem.app.prod" = TRUE) # Activa el modo producción

MetaStat::run_app(host = "0.0.0.0", port =3838) # Cambia MetaStat por el nombre de tu paquete

# Para publicar en shinyapps.io: rsconnect::deployApp()
# Las credenciales se configuran una sola vez en la consola con
# rsconnect::setAccountInfo(); nunca deben escribirse en este archivo.
