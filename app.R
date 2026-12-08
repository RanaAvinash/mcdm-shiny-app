# Launch the app from RStudio with the "Run App" button or shiny::runApp().
# Loads the package from source so edits take effect without reinstalling.
pkgload::load_all(export_all = FALSE, helpers = FALSE, attach_testthat = FALSE)
options(shiny.maxRequestSize = 30 * 1024^2)
mcdmapp::run_app()
