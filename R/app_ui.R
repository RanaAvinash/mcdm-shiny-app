#' @import shiny
NULL

#' The application user interface
#' @keywords internal
app_ui <- function(request) {
  bslib::page_navbar(
    title = "MCDM Studio",
    id = "main",
    bg = "#264653",
    inverse = TRUE,
    theme = bslib::bs_theme(version = 5, primary = "#264653", secondary = "#6c757d"),
    header = tags$head(tags$link(rel = "stylesheet", href = "mcdmapp-www/custom.css")),
    bslib::nav_panel("Home", mod_home_ui("home")),
    bslib::nav_panel("Fuzzy Delphi", mod_fdelphi_ui("fdelphi")),
    bslib::nav_panel("AHP", mod_ahp_ui("ahp", fuzzy = FALSE)),
    bslib::nav_panel("Fuzzy AHP", mod_ahp_ui("fahp", fuzzy = TRUE)),
    bslib::nav_panel("ISM", mod_ism_ui("ism")),
    bslib::nav_panel("TISM", mod_tism_ui("tism")),
    bslib::nav_panel("MICMAC", mod_micmac_ui("micmac")),
    bslib::nav_spacer(),
    bslib::nav_panel("Project", mod_project_ui("project"))
  )
}
