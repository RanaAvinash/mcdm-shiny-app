#' Run the MCDM Studio Shiny app
#'
#' @param ... Arguments passed to [shiny::shinyApp()] options, such as
#'   `port` or `launch.browser`.
#' @export
run_app <- function(...) {
  shiny::addResourcePath("mcdmapp-www", system.file("app", "www", package = "mcdmapp"))
  shiny::shinyApp(ui = app_ui, server = app_server, options = list(...))
}
