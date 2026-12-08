# Fuzzy Delphi module ---------------------------------------------------------------

mod_fdelphi_ui <- function(id) {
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
          numericInput(ns("n_factors"), "Factors", 6, min = 1, max = 60, width = "50%"),
          numericInput(ns("n_experts"), "Experts", 5, min = 2, max = 200, width = "50%")),
      actionButton(ns("resize"), "Set up blank grid", class = "btn-sm btn-outline-secondary"),
      hr(),
      h5("Settings"),
      radioButtons(ns("scale"), "Linguistic scale", c("5-point" = "5", "7-point" = "7"), inline = TRUE),
      selectInput(ns("aggregation"), "Aggregation",
                  c("Min / geometric mean / max" = "minmax_geo",
                    "Min / arithmetic mean / max" = "minmax_mean",
                    "Average TFN" = "average")),
      sliderInput(ns("threshold"), "Acceptance threshold", 0.3, 0.9, 0.7, step = 0.05),
      checkboxInput(ns("require_consensus"), "Also require expert consensus", FALSE),
      div(class = "d-flex gap-2",
          numericInput(ns("d_threshold"), "Consensus d <=", 0.2, 0.05, 1, 0.05, width = "50%"),
          numericInput(ns("pct_threshold"), "Experts agreeing >=", 0.75, 0.5, 1, 0.05, width = "50%")),
      actionButton(ns("run"), "Run Fuzzy Delphi", class = "btn-primary w-100")
    ),
    bslib::navset_card_tab(
      id = ns("tabs"),
      bslib::nav_panel("Input",
        bslib::layout_columns(col_widths = c(4, 8),
          div(h6("Factors"), rhandsontable::rHandsontableOutput(ns("factors"))),
          div(h6("Ratings (rows = experts, columns = factor ids)"),
              p(class = "small text-muted", "Enter a scale code or label. The scale in use is shown below."),
              rhandsontable::rHandsontableOutput(ns("ratings")),
              h6(class = "mt-3", "Scale"), tableOutput(ns("scale_table"))))),
      bslib::nav_panel("Results",
        uiOutput(ns("summary")),
        DT::DTOutput(ns("table"), fill = FALSE),
        div(class = "d-flex gap-2 mt-2",
            downloadButton(ns("xlsx"), "Download results (.xlsx)", class = "btn-sm btn-outline-secondary"),
            actionButton(ns("push"), "Send accepted factors to ISM, AHP and Fuzzy AHP",
                         class = "btn-sm btn-outline-primary"))),
      bslib::nav_panel("Chart",
        plotOutput(ns("plot"), height = "520px", fill = FALSE), plot_download_ui(ns, "plot")),
      bslib::nav_panel("Sensitivity",
        p(class = "small text-muted", "Decision for each factor as the threshold changes."),
        DT::DTOutput(ns("sens"), fill = FALSE)),
      bslib::nav_panel("Expert distances",
        p(class = "small text-muted", "Distance of each expert's rating from the factor's average TFN."),
        DT::DTOutput(ns("dist"), fill = FALSE)),
      bslib::nav_panel("Method",
        help_card(
          p("Each rating is mapped to a triangular fuzzy number (l, m, u). Per factor, ratings are combined
             (by default l = minimum, m = geometric mean, u = maximum), defuzzified by centre of area,
             S = (l + m + u) / 3, and accepted when S is at least the threshold."),
          p("Consensus: for each expert, d = sqrt(((l - l_avg)^2 + (m - m_avg)^2 + (u - u_avg)^2) / 3)
             against the average TFN. A factor reaches consensus when the share of experts with d <= 0.2
             is at least 75% (Cheng and Lin, 2002)."))))
  )
}

mod_fdelphi_server <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    st <- reactiveValues(version = 0)
    observeEvent(rv$reload, { st$version <- st$version + 1 }, ignoreInit = TRUE)

    scale <- reactive({
      if (!is.null(rv$fd$scale)) rv$fd$scale else fdelphi_scale(input$scale)
    })
    observeEvent(input$scale, { if (!is.null(rv$fd)) rv$fd$scale <- NULL }, ignoreInit = TRUE)

    blank <- function(nf, ne) {
      f <- default_ids("F", nf); e <- default_ids("E", ne)
      r <- as.data.frame(matrix("", ne, nf, dimnames = list(e$id, f$id)), stringsAsFactors = FALSE)
      list(factors = f, experts = e, ratings = r, scale = NULL)
    }
    observe({ if (is.null(rv$fd)) { rv$fd <- blank(6, 5); st$version <- st$version + 1 } })

    observeEvent(input$example, {
      ex <- example_fdelphi()
      rv$fd <- list(factors = ex$factors, experts = ex$experts, ratings = ex$ratings, scale = NULL)
      updateRadioButtons(session, "scale", selected = "5")
      updateNumericInput(session, "n_factors", value = nrow(ex$factors))
      updateNumericInput(session, "n_experts", value = nrow(ex$ratings))
      st$version <- st$version + 1
    })
    observeEvent(input$resize, {
      old <- rv$fd
      new <- blank(input$n_factors, input$n_experts)
      keep_f <- intersect(new$factors$id, old$factors$id)
      new$factors$name[match(keep_f, new$factors$id)] <- old$factors$name[match(keep_f, old$factors$id)]
      keep_e <- intersect(rownames(new$ratings), rownames(old$ratings))
      if (length(keep_f) && length(keep_e))
        new$ratings[keep_e, keep_f] <- old$ratings[keep_e, keep_f]
      rv$fd <- new
      st$version <- st$version + 1
    })
    observeEvent(input$upload, {
      x <- safely_run(read_fdelphi(input$upload$datapath))
      req(x)
      sc <- x$scale
      if (!is.null(sc) && length(validate_scale(sc))) { notify_errors(validate_scale(sc)); sc <- NULL }
      rv$fd <- list(factors = x$factors, experts = default_ids("E", nrow(x$ratings)),
                    ratings = x$ratings, scale = sc)
      st$version <- st$version + 1
      showNotification("Template loaded.", type = "message")
    })
    output$template <- downloadHandler(
      filename = function() "fuzzy_delphi_template.xlsx",
      content = function(file) {
        fd <- rv$fd
        ex <- data.frame(id = rownames(fd$ratings), name = "", stringsAsFactors = FALSE)
        write_template_fdelphi(file, fd$factors, ex, scale())
      })

    output$factors <- rhandsontable::renderRHandsontable({
      st$version
      hot_idname(isolate(rv$fd$factors))
    })
    output$ratings <- rhandsontable::renderRHandsontable({
      st$version
      r <- isolate(rv$fd$ratings)
      df <- data.frame(lapply(r, as.character), stringsAsFactors = FALSE, check.names = FALSE)
      df[is.na(df)] <- ""
      rhandsontable::rhandsontable(df, rowHeaders = rownames(r), useTypes = FALSE) |>
        rhandsontable::hot_cols(colWidths = 70, halign = "htCenter")
    })
    output$scale_table <- renderTable(scale(), digits = 2)

    observeEvent(input$factors, {
      f <- read_idname(input$factors)
      if (!is.null(f) && nrow(f) == ncol(rv$fd$ratings)) {
        if (!identical(f$id, colnames(rv$fd$ratings))) {
          names(rv$fd$ratings) <- f$id
          rv$fd$factors <- f
          st$version <- st$version + 1
        } else rv$fd$factors <- f
      }
    })
    observeEvent(input$ratings, {
      m <- hot_data(input$ratings)
      if (!is.null(m) && ncol(m) == ncol(rv$fd$ratings) && nrow(m) == nrow(rv$fd$ratings)) {
        df <- as.data.frame(m, stringsAsFactors = FALSE)
        rownames(df) <- rownames(rv$fd$ratings); names(df) <- names(rv$fd$ratings)
        rv$fd$ratings <- df
      }
    })

    observeEvent(input$run, {
      errs <- fdelphi_validate(rv$fd$ratings, scale())
      if (notify_errors(errs)) return()
      rv$fd_res <- safely_run(fdelphi_run(
        rv$fd$ratings, scale(), input$aggregation, input$threshold,
        input$d_threshold, input$pct_threshold, input$require_consensus))
      if (!is.null(rv$fd_res)) {
        rv$fd_res$names <- name_map(rv$fd$factors)
        bslib::nav_select("tabs", "Results", session = session)
      }
    })

    output$summary <- renderUI({
      res <- rv$fd_res
      req(res)
      tb <- res$table
      div(class = "mb-2",
          strong(sprintf("%d of %d factors accepted", sum(tb$decision == "Accept"), nrow(tb))),
          span(class = "text-muted", sprintf(" | %d experts | threshold %.2f | %d factors reach consensus",
                                             res$settings$n_experts, res$settings$threshold, sum(tb$consensus))))
    })
    output$table <- DT::renderDT({
      res <- rv$fd_res; req(res)
      tb <- res$table
      tb <- cbind(factor = tb$factor, name = unname(res$names[tb$factor]), tb[, -1])
      dt_table(tb) |>
        DT::formatStyle("decision", color = DT::styleEqual(c("Accept", "Reject"), c(col_accept, "#999999")),
                        fontWeight = "bold") |>
        DT::formatPercentage("pct_agree", 0)
    })
    fd_plot <- reactive({ req(rv$fd_res); plot_fdelphi(rv$fd_res, rv$fd_res$names) })
    output$plot <- renderPlot(fd_plot(), res = 96)
    plot_download_server(output, "plot", fd_plot, "fuzzy_delphi_scores")
    output$sens <- DT::renderDT({
      req(rv$fd_res)
      s <- fdelphi_sensitivity(rv$fd_res)
      w <- stats::reshape(s, idvar = "factor", timevar = "threshold", direction = "wide")
      names(w) <- sub("decision\\.", "t = ", names(w))
      dt_table(w)
    })
    output$dist <- DT::renderDT({ req(rv$fd_res); dt_matrix(rv$fd_res$distances) })
    output$xlsx <- downloadHandler(
      filename = function() "fuzzy_delphi_results.xlsx",
      content = function(file) {
        res <- rv$fd_res; req(res)
        write_results_xlsx(list(results = res$table, distances = res$distances,
                                sensitivity = fdelphi_sensitivity(res),
                                ratings = rv$fd$ratings, scale = scale(),
                                settings = data.frame(setting = names(res$settings),
                                                      value = vapply(res$settings, as.character, ""))), file)
      })
    observeEvent(input$push, {
      res <- rv$fd_res; req(res)
      acc <- res$table$factor[res$table$decision == "Accept"]
      if (!length(acc)) { showNotification("No accepted factors to send.", type = "warning"); return() }
      f <- rv$fd$factors[rv$fd$factors$id %in% acc, c("id", "name")]
      rv$shared_factors <- f
      rv$shared_version <- (rv$shared_version %||% 0) + 1
      showNotification(sprintf("%d accepted factors sent. Open ISM, AHP or Fuzzy AHP and click 'Use Fuzzy Delphi factors'.",
                               nrow(f)), type = "message", duration = 8)
    })
  })
}
