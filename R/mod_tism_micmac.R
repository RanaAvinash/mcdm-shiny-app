# TISM module ---------------------------------------------------------------------

mod_tism_ui <- function(id) {
  ns <- NS(id)
  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 330,
      p(class = "small", "TISM builds on the ISM tab: run ISM first, then explain each link here."),
      uiOutput(ns("status")),
      downloadButton(ns("template"), "Interpretation template", class = "btn-sm btn-outline-secondary"),
      fileInput(ns("upload"), "Upload filled interpretations (.xlsx)", accept = ".xlsx"),
      actionButton(ns("reset"), "Rebuild link list from ISM", class = "btn-sm btn-outline-secondary"),
      hr(),
      actionButton(ns("run"), "Build TISM model", class = "btn-primary w-100")
    ),
    bslib::navset_card_tab(
      id = ns("tabs"),
      bslib::nav_panel("Interpretations",
        p(class = "small text-muted",
          "Links in the ISM digraph are kept by default. Tick 'keep' on transitive links you consider significant, and write
           how 'from' influences 'to' for every kept link."),
        rhandsontable::rHandsontableOutput(ns("links"))),
      bslib::nav_panel("TISM digraph",
        uiOutput(ns("messages")),
        div(class = "d-flex gap-4",
            radioButtons(ns("view"), NULL, c("Interactive" = "interactive", "Static (for papers)" = "static"), inline = TRUE),
            checkboxInput(ns("show_names"), "Show factor names in the boxes", TRUE)),
        conditionalPanel(sprintf("input['%s'] == 'interactive'", ns("view")),
          p(class = "small text-muted", "Hover over a link number to read its interpretation. Orange links are significant transitive links. Scroll to zoom, drag to pan."),
          plotly::plotlyOutput(ns("digraph_i"), height = "640px", fill = FALSE)),
        conditionalPanel(sprintf("input['%s'] == 'static'", ns("view")),
          plotOutput(ns("digraph"), height = "640px", fill = FALSE)),
        p(class = "small text-muted mt-2 mb-0", "Downloads use the static, publication-ready version."),
        plot_download_ui(ns, "digraph"),
        h6(class = "mt-3", "Link key"), DT::DTOutput(ns("key"), fill = FALSE),
        downloadButton(ns("xlsx"), "Download results (.xlsx)", class = "btn-sm btn-outline-secondary mt-2")),
      bslib::nav_panel("Interpretive matrix", DT::DTOutput(ns("imatrix"), fill = FALSE)),
      bslib::nav_panel("Method",
        help_card(
          p("TISM (Sushil, 2012) answers 'how' and 'why' for each ISM link. The ISM levels are kept;
             every direct link carries its interpretation, and significant transitive links are added as dashed
             arrows. Numbers on the arrows refer to the link key."))))
  )
}

mod_tism_server <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
    st <- reactiveValues(version = 0)
    observeEvent(rv$reload, { st$version <- st$version + 1 }, ignoreInit = TRUE)
    observe({
      r <- rv$ism_res
      if (!is.null(r) && is.null(rv$tism_links)) {
        rv$tism_links <- tism_links(r)
        st$version <- isolate(st$version) + 1
      }
    })
    observeEvent(input$reset, {
      req(rv$ism_res)
      rv$tism_links <- tism_links(rv$ism_res)
      st$version <- st$version + 1
    })
    output$status <- renderUI({
      r <- rv$ism_res
      if (is.null(r)) div(class = "alert alert-warning small", "No ISM result yet. Run ISM first.")
      else div(class = "alert alert-success small py-2",
               sprintf("Using ISM with %d factors and %d levels.", nrow(r$frm), max(r$levels)))
    })
    output$template <- downloadHandler(
      filename = function() "tism_interpretations.xlsx",
      content = function(file) { req(rv$tism_links); write_template_tism(file, rv$tism_links) })
    observeEvent(input$upload, {
      req(rv$ism_res)
      d <- safely_run(read_tism(input$upload$datapath))
      req(d)
      rv$tism_links <- tism_merge(tism_links(rv$ism_res), d)
      st$version <- st$version + 1
      showNotification("Interpretations loaded.", type = "message")
    })
    output$links <- rhandsontable::renderRHandsontable({
      st$version
      l <- isolate(rv$tism_links)
      req(l)
      rhandsontable::rhandsontable(l, rowHeaders = NULL, stretchH = "all", height = 520) |>
        rhandsontable::hot_col(c("from", "to", "link_type"), readOnly = TRUE) |>
        rhandsontable::hot_col("keep", type = "checkbox") |>
        rhandsontable::hot_cols(colWidths = c(60, 60, 90, 50, 500))
    })
    observeEvent(input$links, {
      m <- hot_data(input$links)
      if (!is.null(m) && nrow(m) == nrow(rv$tism_links) && ncol(m) == 5) {
        d <- rv$tism_links
        d$keep <- toupper(m[, 4]) %in% c("TRUE", "1")
        d$interpretation <- ifelse(is.na(m[, 5]), "", m[, 5])
        rv$tism_links <- d
      }
    })
    observeEvent(input$run, {
      req(rv$ism_res, rv$tism_links)
      res <- safely_run(tism_run(rv$ism_res, rv$tism_links))
      req(res)
      rv$tism_res <- res
      bslib::nav_select("tabs", "TISM digraph", session = session)
    })
    output$messages <- renderUI({
      r <- rv$tism_res; req(r)
      if (length(r$messages)) div(class = "alert alert-warning small",
        HTML(paste0(sprintf("<b>%d item(s) to complete.</b><br>", length(r$messages)),
                    paste(utils::head(r$messages, 6), collapse = "<br>"),
                    if (length(r$messages) > 6) "<br>... see the Interpretations tab." else "")))
      else div(class = "alert alert-success small py-2", "Every kept link has an interpretation.")
    })
    digraph <- reactive({
      r <- rv$tism_res; req(r, rv$ism_res)
      plot_digraph(rv$ism_res$levels, r$edges, if (isTRUE(input$show_names)) rv$ism_res$names,
                   numbered = TRUE, title = "TISM model")
    })
    output$digraph <- renderPlot(digraph(), res = 96)
    output$digraph_i <- plotly::renderPlotly({
      r <- rv$tism_res; req(r, rv$ism_res)
      plotly_digraph(rv$ism_res$levels, r$edges, if (isTRUE(input$show_names)) rv$ism_res$names,
                     rv$ism_res$power, title = "TISM model")
    })
    plot_download_server(output, "digraph", digraph, "tism_digraph", 10, 8)
    output$key <- DT::renderDT({
      r <- rv$tism_res; req(r)
      dt_table(r$edges[, c("no", "from", "to", "type", "interpretation")], page = 50)
    })
    output$imatrix <- DT::renderDT({ r <- rv$tism_res; req(r); dt_matrix(r$interpretive_matrix) })
    output$xlsx <- downloadHandler(
      filename = function() "tism_results.xlsx",
      content = function(file) {
        r <- rv$tism_res; req(r)
        write_results_xlsx(list(link_key = r$edges, interpretive_matrix = r$interpretive_matrix,
                                links = rv$tism_links), file)
      })
  })
}

# MICMAC module -------------------------------------------------------------------

mod_micmac_ui <- function(id) {
  ns <- NS(id)
  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 330,
      radioButtons(ns("source"), "Reachability matrix",
                   c("From the ISM tab" = "ism", "Upload a 0/1 matrix (.xlsx)" = "upload")),
      conditionalPanel(sprintf("input['%s'] == 'upload'", ns("source")),
        fileInput(ns("upload"), NULL, accept = ".xlsx"),
        p(class = "small text-muted", "First sheet: factor ids in the first column and first row, 0/1 (or 1*) inside.
           Transitivity is applied before the analysis.")),
      radioButtons(ns("tie"), "A factor exactly on a cut line counts as",
                   c("Low" = "low", "High" = "high"), inline = TRUE),
      actionButton(ns("run"), "Run MICMAC", class = "btn-primary w-100")
    ),
    bslib::navset_card_tab(
      id = ns("tabs"),
      bslib::nav_panel("Plot",
        uiOutput(ns("summary")),
        checkboxInput(ns("show_names"), "Show factor names", TRUE),
        plotOutput(ns("plot"), height = "620px", fill = FALSE), plot_download_ui(ns, "plot")),
      bslib::nav_panel("Table",
        DT::DTOutput(ns("table"), fill = FALSE),
        downloadButton(ns("xlsx"), "Download results (.xlsx)", class = "btn-sm btn-outline-secondary mt-2")),
      bslib::nav_panel("Method",
        help_card(
          p(HTML("MICMAC (matrice d'impacts crois&eacute;s multiplication appliqu&eacute;e &agrave; un classement) plots each factor's
             dependence power (column sum) against its driving power (row sum) from the final reachability matrix.
             Both axes are split at n / 2:")),
          tags$ul(tags$li("I. Autonomous: weak driving and weak dependence."),
                  tags$li("II. Dependent: weak driving, strong dependence."),
                  tags$li("III. Linkage: strong driving and strong dependence; unstable."),
                  tags$li("IV. Independent (driving): strong driving, weak dependence.")))))
  )
}

mod_micmac_server <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
    observeEvent(input$run, {
      if (input$source == "ism") {
        if (is.null(rv$ism_res)) { notify_errors("Run ISM first, or upload a matrix."); return() }
        frm <- rv$ism_res$frm
        nm <- rv$ism_res$names
      } else {
        req(input$upload)
        m <- safely_run({
          d <- readxl::read_excel(input$upload$datapath, sheet = 1, col_types = "text", .name_repair = "minimal")
          ids <- as.character(d[[1]])
          x <- as.matrix(d[, -1])
          x <- gsub("\\*", "", x)
          x <- matrix(suppressWarnings(as.integer(x)), nrow(x), dimnames = list(ids, names(d)[-1]))
          if (nrow(x) != ncol(x) || any(is.na(x)) || any(!x %in% c(0, 1)))
            stop("The matrix must be square and contain only 0 and 1.")
          diag(x) <- 1L
          ism_closure(x)$frm
        })
        req(!is.null(m))
        frm <- m; nm <- NULL
      }
      rv$micmac_res <- list(table = micmac_run(frm, input$tie), names = nm)
    })
    output$summary <- renderUI({
      r <- rv$micmac_res; req(r)
      tb <- table(factor(r$table$cluster, levels = c("I. Autonomous", "II. Dependent", "III. Linkage",
                                                     "IV. Independent (driving)")))
      div(class = "small mb-2", paste(sprintf("%s: %d", names(tb), as.integer(tb)), collapse = " | "),
          if (any(r$table$on_boundary)) span(class = "text-warning",
            sprintf(" | on a cut line: %s", paste(r$table$factor[r$table$on_boundary], collapse = ", "))))
    })
    mm_plot <- reactive({
      r <- rv$micmac_res; req(r)
      plot_micmac(r$table, if (isTRUE(input$show_names)) r$names)
    })
    output$plot <- renderPlot(mm_plot(), res = 96)
    plot_download_server(output, "plot", mm_plot, "micmac", 9, 8)
    output$table <- DT::renderDT({
      r <- rv$micmac_res; req(r)
      d <- r$table
      if (!is.null(r$names)) d <- cbind(d[1], name = unname(r$names[d$factor]), d[-1])
      dt_table(d)
    })
    output$xlsx <- downloadHandler(
      filename = function() "micmac_results.xlsx",
      content = function(file) { req(rv$micmac_res); write_results_xlsx(list(micmac = rv$micmac_res$table), file) })
  })
}
