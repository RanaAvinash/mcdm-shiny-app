# Home, project and report -----------------------------------------------------------

project_keys <- function() {
  c("fd", "fd_res", "fd_rounds", "ahp_in", "ahp_res", "fahp_in", "fahp_res", "ism_in", "ism_res",
    "tism_links", "tism_res", "micmac_res", "shared_factors")
}

mod_home_ui <- function(id) {
  ns <- NS(id)
  method <- function(title, text, tab) {
    bslib::card(bslib::card_header(title), bslib::card_body(class = "small", p(text)))
  }
  div(class = "container-fluid py-3",
    h3("MCDM Studio"),
    p(class = "lead", "Run Fuzzy Delphi, AHP, Fuzzy AHP, ISM, TISM and MICMAC in one place."),
    bslib::layout_column_wrap(width = 1 / 3,
      method("1. Fuzzy Delphi", "Screen candidate factors with expert ratings on a linguistic scale. Send the accepted factors to the other tabs."),
      method("2. AHP", "Weight criteria and rank alternatives from Saaty pairwise comparisons, with consistency checks and sensitivity analysis."),
      method("3. Fuzzy AHP", "The same comparisons as triangular fuzzy numbers, weighted with Buckley's or Chang's method."),
      method("4. ISM", "Build a level-based hierarchy from an SSIM (V, A, X, O) with reachability, transitivity and level partitions."),
      method("5. TISM", "Add the interpretation of each link and significant transitive links to the ISM model."),
      method("6. MICMAC", "Classify factors by driving and dependence power into four clusters.")),
    h5(class = "mt-4", "How to use it"),
    tags$ol(
      tags$li("Open a method tab and click 'Load example' to see how it works, or download the Excel template, fill it in and upload it."),
      tags$li("You can also type directly into the grids. Pairwise matrices and SSIMs need only the upper triangle."),
      tags$li("Click Run. Results, checks and charts appear in the tabs on the right; each has its own download buttons."),
      tags$li("Use the Project tab to save your work to a file, reload it later, and download one report with every result.")))
}

mod_project_ui <- function(id) {
  ns <- NS(id)
  div(class = "container-fluid py-3",
    bslib::layout_columns(col_widths = c(6, 6),
      bslib::card(bslib::card_header("Save and load"),
        bslib::card_body(
          p(class = "small", "Save all inputs, settings and results as an .rds file, and load it later to continue."),
          textInput(ns("title"), "Study title", "My MCDM study"),
          downloadButton(ns("save"), "Save project (.rds)", class = "btn-outline-primary"),
          fileInput(ns("load"), "Load project (.rds)", accept = ".rds"))),
      bslib::card(bslib::card_header("Report"),
        bslib::card_body(
          p(class = "small", "One document with the settings, intermediate matrices, results and figures of every method you have run."),
          radioButtons(ns("format"), "Format", c("HTML" = "html", "Word" = "docx"), inline = TRUE),
          downloadButton(ns("report"), "Download report", class = "btn-primary"),
          downloadButton(ns("all_xlsx"), "All result tables (.xlsx)", class = "btn-outline-secondary mt-2"),
          uiOutput(ns("done"))))))
}

mod_project_server <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
    output$save <- downloadHandler(
      filename = function() paste0(gsub("[^A-Za-z0-9_-]+", "_", input$title), ".rds"),
      content = function(file) {
        x <- lapply(stats::setNames(project_keys(), project_keys()), function(k) rv[[k]])
        x$meta <- list(title = input$title, saved = Sys.time(),
                       version = as.character(utils::packageVersion("mcdmapp")))
        saveRDS(x, file)
      })
    observeEvent(input$load, {
      x <- tryCatch(readRDS(input$load$datapath), error = function(e) NULL)
      if (!is.list(x) || is.null(x$meta)) { notify_errors("This file is not an MCDM Studio project."); return() }
      for (k in project_keys()) rv[[k]] <- x[[k]]
      rv$reload <- (rv$reload %||% 0) + 1
      updateTextInput(session, "title", value = x$meta$title)
      showNotification("Project loaded. Open each tab to see its inputs and results.", type = "message")
    })
    output$done <- renderUI({
      done <- c("Fuzzy Delphi" = !is.null(rv$fd_res), "AHP" = !is.null(rv$ahp_res),
                "Fuzzy AHP" = !is.null(rv$fahp_res), "ISM" = !is.null(rv$ism_res),
                "TISM" = !is.null(rv$tism_res), "MICMAC" = !is.null(rv$micmac_res))
      p(class = "small text-muted mt-2",
        if (any(done)) paste("Included:", paste(names(done)[done], collapse = ", "))
        else "Run at least one method to build a report.")
    })
    output$all_xlsx <- downloadHandler(
      filename = function() "mcdm_results.xlsx",
      content = function(file) write_results_xlsx(all_result_tables(rv), file))
    output$report <- downloadHandler(
      filename = function() paste0("mcdm_report.", input$format),
      content = function(file) {
        if (!requireNamespace("rmarkdown", quietly = TRUE) || !rmarkdown::pandoc_available())
          stop("Reports need the 'rmarkdown' package and pandoc (included with RStudio).")
        id <- showNotification("Building the report...", duration = NULL, type = "message")
        on.exit(removeNotification(id), add = TRUE)
        render_report(reactiveValuesToList(rv), file, input$format, input$title)
      })
  })
}

#' Every available result table, prefixed by method, for one Excel workbook
#' @keywords internal
all_result_tables <- function(rv) {
  out <- list()
  add <- function(prefix, tabs) for (n in names(tabs)) out[[paste0(prefix, "_", n)]] <<- tabs[[n]]
  if (!is.null(rv$fd_res)) add("FD", list(results = rv$fd_res$table))
  if (length(rv$fd_rounds)) {
    cmp <- fdelphi_rounds_compare(rv$fd_rounds)
    add("FD", list(rounds = cmp$summary, round_scores = rounds_tables(cmp, rv$fd_rounds)$scores,
                   round_changes = cmp$changes))
  }
  if (!is.null(rv$ahp_res)) add("AHP", results_tables_ahp(rv$ahp_res, FALSE))
  if (!is.null(rv$fahp_res)) add("FAHP", results_tables_ahp(rv$fahp_res, TRUE))
  if (!is.null(rv$ism_res)) add("ISM", results_tables_ism(rv$ism_res))
  if (!is.null(rv$tism_res)) add("TISM", list(link_key = rv$tism_res$edges,
                                              interp_matrix = rv$tism_res$interpretive_matrix))
  if (!is.null(rv$micmac_res)) add("MICMAC", list(results = rv$micmac_res$table))
  if (!length(out)) out$note <- data.frame(note = "No results yet.")
  out
}

#' Render the study report
#'
#' @param state List of app state (inputs and results).
#' @param file Output path.
#' @param format "html" or "docx".
#' @param title Report title.
#' @export
render_report <- function(state, file, format = c("html", "docx"), title = "MCDM study") {
  format <- match.arg(format)
  tpl <- system.file("reports", "report.Rmd", package = "mcdmapp")
  if (!nzchar(tpl)) stop("Report template not found.")
  tmp <- tempfile("report"); dir.create(tmp)
  file.copy(tpl, file.path(tmp, "report.Rmd"))
  out <- rmarkdown::render(
    file.path(tmp, "report.Rmd"),
    output_format = if (format == "html") rmarkdown::html_document(toc = TRUE, self_contained = TRUE)
                    else rmarkdown::word_document(toc = TRUE),
    params = list(state = state, title = title),
    envir = new.env(parent = globalenv()), quiet = TRUE)
  file.copy(out, file, overwrite = TRUE)
  invisible(file)
}
