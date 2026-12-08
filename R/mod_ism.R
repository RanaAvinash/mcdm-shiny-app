# ISM module ----------------------------------------------------------------------

mod_ism_ui <- function(id) {
  ns <- NS(id)
  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 330,
      h5("Data"),
      div(class = "d-flex gap-2 flex-wrap",
          actionButton(ns("example"), "Load example", class = "btn-sm btn-outline-primary"),
          downloadButton(ns("template"), "Template", class = "btn-sm btn-outline-secondary")),
      fileInput(ns("upload"), "Upload filled template (.xlsx)", accept = ".xlsx"),
      div(class = "d-flex gap-2",
          numericInput(ns("n_factors"), "Factors", 6, 2, 40, width = "50%"),
          numericInput(ns("n_experts"), "Experts", 1, 1, 50, width = "50%")),
      div(class = "d-flex gap-2 flex-wrap",
          actionButton(ns("resize"), "Set up blank SSIM", class = "btn-sm btn-outline-secondary"),
          actionButton(ns("use_fd"), "Use Fuzzy Delphi factors", class = "btn-sm btn-outline-secondary")),
      hr(),
      h5("Settings"),
      sliderInput(ns("threshold"), "Group rule: keep a link when this share of experts reports it",
                  0.1, 1, 0.5, step = 0.05),
      actionButton(ns("run"), "Run ISM", class = "btn-primary w-100")
    ),
    bslib::navset_card_tab(
      id = ns("tabs"),
      bslib::nav_panel("Input",
        bslib::layout_columns(col_widths = c(4, 8),
          div(h6("Factors"), rhandsontable::rHandsontableOutput(ns("factors")),
              h6(class = "mt-3", "Experts"), rhandsontable::rHandsontableOutput(ns("experts"))),
          div(selectInput(ns("sel_expert"), "SSIM of expert", NULL),
              rhandsontable::rHandsontableOutput(ns("ssim")),
              help_card(p("Upper triangle only. V: row i influences column j. A: j influences i.
                           X: both influence each other. O: no relation."))))),
      bslib::nav_panel("Reachability",
        uiOutput(ns("checks")),
        h6("Initial reachability matrix"), DT::DTOutput(ns("irm"), fill = FALSE),
        h6(class = "mt-3", "Final reachability matrix (1* = added by transitivity)"), DT::DTOutput(ns("frm"), fill = FALSE),
        downloadButton(ns("xlsx"), "Download results (.xlsx)", class = "btn-sm btn-outline-secondary mt-2")),
      bslib::nav_panel("Level partitions",
        DT::DTOutput(ns("levels_tbl"), fill = FALSE),
        h6(class = "mt-3", "Iterations"), DT::DTOutput(ns("iterations"), fill = FALSE)),
      bslib::nav_panel("Conical matrix", DT::DTOutput(ns("conical"), fill = FALSE)),
      bslib::nav_panel("Digraph",
        div(class = "d-flex gap-4",
            radioButtons(ns("view"), NULL, c("Interactive" = "interactive", "Static (for papers)" = "static"), inline = TRUE),
            checkboxInput(ns("show_names"), "Show factor names in the boxes", TRUE)),
        conditionalPanel(sprintf("input['%s'] == 'interactive'", ns("view")),
          p(class = "small text-muted", "Hover over a factor or a link number for details. Scroll to zoom, drag to pan."),
          plotly::plotlyOutput(ns("digraph_i"), height = "640px", fill = FALSE)),
        conditionalPanel(sprintf("input['%s'] == 'static'", ns("view")),
          plotOutput(ns("digraph"), height = "640px", fill = FALSE)),
        p(class = "small text-muted mt-2 mb-0", "Downloads use the static, publication-ready version."),
        plot_download_ui(ns, "digraph")),
      bslib::nav_panel("Method",
        help_card(
          p("The SSIM is converted to an initial reachability matrix (V: 1/0, A: 0/1, X: 1/1, O: 0/0, diagonal 1).
             Transitivity is applied with Warshall's algorithm; added entries are marked 1*."),
          p("Level partitions: a factor whose reachability set equals the intersection of its reachability and
             antecedent sets takes the current level and is removed; this repeats until every factor has a level."),
          p("Driving power is the row sum and dependence power the column sum of the final reachability matrix.
             The digraph keeps links that survive transitive reduction; factors in a cycle share a level and are
             joined by two-way arrows."))))
  )
}

mod_ism_server <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
    st <- reactiveValues(version = 0, mversion = 0)
    observeEvent(rv$reload, {
      st$version <- st$version + 1; st$mversion <- st$mversion + 1
      if (!is.null(rv$ism_in)) {
        updateNumericInput(session, "n_factors", value = nrow(rv$ism_in$factors))
        updateNumericInput(session, "n_experts", value = nrow(rv$ism_in$experts))
      }
    }, ignoreInit = TRUE)

    conform <- function(x) {
      ids <- x$factors$id
      s <- list()
      for (e in x$experts$id) {
        m <- reshape_square(x$ssims[[e]], ids)
        diag(m) <- "-"
        s[[e]] <- m
      }
      x$ssims <- s
      x
    }
    set_input <- function(x) {
      rv$ism_in <- conform(x)
      st$version <- st$version + 1
      st$mversion <- st$mversion + 1
      updateNumericInput(session, "n_factors", value = nrow(x$factors))
      updateNumericInput(session, "n_experts", value = nrow(x$experts))
    }
    blank <- function(nf, ne) list(factors = default_ids("F", nf), experts = default_ids("E", ne), ssims = list())
    observe({ if (is.null(rv$ism_in)) isolate(set_input(blank(6, 1))) })

    observeEvent(input$example, set_input(example_ism()))
    observeEvent(input$resize, {
      old <- rv$ism_in
      x <- blank(input$n_factors, input$n_experts)
      keep <- intersect(x$factors$id, old$factors$id)
      x$factors$name[match(keep, x$factors$id)] <- old$factors$name[match(keep, old$factors$id)]
      x$ssims <- old$ssims
      set_input(x)
    })
    observeEvent(input$use_fd, {
      f <- rv$shared_factors
      if (is.null(f) || nrow(f) < 2) {
        showNotification("Run Fuzzy Delphi and send at least 2 accepted factors first.", type = "warning")
        return()
      }
      set_input(list(factors = f, experts = rv$ism_in$experts, ssims = list()))
    })
    observeEvent(input$upload, {
      x <- safely_run(read_ism(input$upload$datapath))
      req(x)
      x$experts <- data.frame(id = names(x$ssims), name = "", stringsAsFactors = FALSE)
      set_input(x)
      showNotification("Template loaded.", type = "message")
    })
    output$template <- downloadHandler(
      filename = function() "ism_template.xlsx",
      content = function(file) write_template_ism(file, rv$ism_in$factors, rv$ism_in$experts))

    output$factors <- rhandsontable::renderRHandsontable({ st$version; hot_idname(isolate(rv$ism_in$factors)) })
    output$experts <- rhandsontable::renderRHandsontable({ st$version; hot_idname(isolate(rv$ism_in$experts)) })
    for (part in c("factors", "experts")) local({
      p <- part
      observeEvent(input[[p]], {
        d <- read_idname(input[[p]])
        x <- rv$ism_in
        if (is.null(d) || nrow(d) != nrow(x[[p]])) return()
        if (!identical(d$id, x[[p]]$id)) {
          if (any(duplicated(d$id))) { notify_errors("Ids must be unique."); return() }
          if (p == "factors") for (e in names(x$ssims)) dimnames(x$ssims[[e]]) <- list(d$id, d$id)
          else names(x$ssims) <- d$id
          x[[p]] <- d
          set_input(x)
        } else {
          x[[p]] <- d
          rv$ism_in <- x
        }
      })
    })
    observe({
      st$version
      x <- rv$ism_in; req(x)
      updateSelectInput(session, "sel_expert", choices = x$experts$id,
                        selected = isolate(if (isTRUE(input$sel_expert %in% x$experts$id)) input$sel_expert))
    })
    output$ssim <- rhandsontable::renderRHandsontable({
      st$mversion
      req(input$sel_expert)
      m <- isolate(rv$ism_in$ssims[[input$sel_expert]])
      req(!is.null(m))
      hot_square(m, "ssim")
    })
    observeEvent(input$ssim, {
      m <- read_square(input$ssim, rv$ism_in$factors$id)
      req(!is.null(m), input$sel_expert)
      diag(m) <- "-"
      rv$ism_in$ssims[[input$sel_expert]] <- m
    })

    observeEvent(input$run, {
      x <- rv$ism_in
      errs <- unlist(lapply(names(x$ssims), function(e) ssim_validate(x$ssims[[e]], paste("SSIM", e))))
      if (notify_errors(errs)) return()
      ss <- if (length(x$ssims) == 1) x$ssims[[1]] else x$ssims
      res <- safely_run(ism_run(ss, input$threshold))
      req(res)
      res$names <- name_map(x$factors)
      res$checks <- ism_check(res)
      rv$ism_res <- res
      rv$tism_links <- NULL
      bslib::nav_select("tabs", "Reachability", session = session)
    })

    res <- reactive(rv$ism_res)
    output$checks <- renderUI({
      r <- res(); req(r)
      if (length(r$checks)) div(class = "alert alert-danger small", HTML(paste(r$checks, collapse = "<br>")))
      else div(class = "alert alert-success small py-2",
               sprintf("Checks passed: the final matrix is reflexive and transitive, all %d factors have a level (%d levels), and the digraph reproduces the reachability matrix.",
                       nrow(r$frm), max(r$levels)))
    })
    output$irm <- DT::renderDT({ r <- res(); req(r); dt_matrix(r$irm) })
    output$frm <- DT::renderDT({
      r <- res(); req(r)
      m <- frm_display(r$frm, r$transitive)
      m <- cbind(m, "Driving power" = rowSums(r$frm))
      m <- rbind(m, "Dependence power" = c(colSums(r$frm), ""))
      dt_matrix(m)
    })
    output$levels_tbl <- DT::renderDT({
      r <- res(); req(r)
      d <- r$power
      d <- cbind(d[1], name = unname(r$names[d$factor]), d[-1])
      dt_table(d[order(d$level, d$factor), ])
    })
    output$iterations <- DT::renderDT({ r <- res(); req(r); dt_table(r$iterations, page = 50) })
    output$conical <- DT::renderDT({
      r <- res(); req(r)
      ord <- rownames(r$conical)
      m <- frm_display(r$frm, r$transitive)[ord, ord]
      m <- cbind(Level = r$levels[ord], m)
      dt_matrix(m)
    })
    digraph <- reactive({
      r <- res(); req(r)
      plot_digraph(r$levels, r$edges, if (isTRUE(input$show_names)) r$names, title = "ISM-based model")
    })
    output$digraph <- renderPlot(digraph(), res = 96)
    output$digraph_i <- plotly::renderPlotly({
      r <- res(); req(r)
      plotly_digraph(r$levels, r$edges, if (isTRUE(input$show_names)) r$names, r$power, title = "ISM-based model")
    })
    plot_download_server(output, "digraph", digraph, "ism_digraph", 10, 8)
    output$xlsx <- downloadHandler(
      filename = function() "ism_results.xlsx",
      content = function(file) { r <- res(); req(r); write_results_xlsx(results_tables_ism(r), file) })
  })
}

#' Collect ISM results as a list of tables for export
#' @keywords internal
results_tables_ism <- function(r) {
  list(IRM = r$irm, FRM = frm_display(r$frm, r$transitive),
       levels = r$power, iterations = r$iterations,
       conical = frm_display(r$frm, r$transitive)[rownames(r$conical), rownames(r$conical)],
       digraph_edges = r$edges)
}
