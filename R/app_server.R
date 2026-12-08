#' The application server
#' @keywords internal
app_server <- function(input, output, session) {
  rv <- reactiveValues()
  mod_fdelphi_server("fdelphi", rv)
  mod_ahp_server("ahp", rv, fuzzy = FALSE)
  mod_ahp_server("fahp", rv, fuzzy = TRUE)
  mod_ism_server("ism", rv)
  mod_tism_server("tism", rv)
  mod_micmac_server("micmac", rv)
  mod_project_server("project", rv)
}
