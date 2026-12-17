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
      actionButton(ns("run"), "Run Fuzzy Delphi", class = "btn-primary w-100"),
      hr(),
      h5("Rounds"),
      uiOutput(ns("round_status")),
      actionButton(ns("save_round"), "Save this run as a round", class = "btn-sm btn-outline-primary w-100")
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
      bslib::nav_panel("Rounds",
        div(class = "d-flex gap-2 flex-wrap align-items-end mb-2",
            numericInput(ns("score_tol"), "Stable if score moves by at most", 0.1, 0, 1, 0.01, width = "220px"),
            numericInput(ns("change_tol"), "and the share of experts changing is at most", 0.15, 0, 1, 0.05,
                         width = "300px"),
            actionButton(ns("example_rounds"), "Load 3-round example", class = "btn-sm btn-outline-primary mb-3"),
            actionButton(ns("drop_round"), "Delete last round", class = "btn-sm btn-outline-danger mb-3")),
        uiOutput(ns("rounds_status")),
        uiOutput(ns("rounds_body"))),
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
             is at least 75% (Cheng and Lin, 2002)."),
          p("Rounds: run a round, then click 'Save this run as a round'. On the Rounds tab, download the
             next-round template, which shows each expert the group result and their own previous rating,
             or start the next round straight in the grid. Each factor is compared with the round before.
             It is stable when its defuzzified score moves by no more than the set amount (default 0.1) and
             no more than the set share of experts change their rating (default 15%, a rule often traced
             to Scheibe, Skutsch and Schofer, 1975). You can stop when every factor in the latest round is
             stable. Both limits can be changed to match the method you follow."))))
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
      st$saved <- NULL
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
    # rounds -------------------------------------------------------------------
    rounds <- reactive(rv$fd_rounds %||% list())
    next_label <- reactive(sprintf("Round %d", length(rounds()) + 1))
    output$round_status <- renderUI({
      n <- length(rounds())
      p(class = "small text-muted mb-2",
        if (n && !is.null(st$saved)) sprintf("%d round%s saved. The current run is saved as %s.",
                                             n, if (n > 1) "s" else "", st$saved)
        else if (n) sprintf("%d round%s saved. The grid is %s.", n, if (n > 1) "s" else "", next_label())
        else "No rounds saved yet. Run the first round, then save it.")
    })
    observeEvent(input$save_round, {
      res <- rv$fd_res
      if (is.null(res)) { showNotification("Run Fuzzy Delphi first.", type = "warning"); return() }
      if (!is.null(st$saved)) {
        showNotification(sprintf("This run is already saved as %s.", st$saved), type = "warning"); return()
      }
      if (!identical(colnames(res$distances), names(rv$fd$ratings)) ||
          !identical(rownames(res$distances), rownames(rv$fd$ratings))) {
        showNotification("The grid changed since the last run. Run again before saving.", type = "warning")
        return()
      }
      lab <- next_label()
      rv$fd_rounds <- c(rounds(), list(fdelphi_round(rv$fd$ratings, res, scale(), lab, rv$fd$factors)))
      st$saved <- lab
      showNotification(sprintf("Saved as %s. See the Rounds tab.", lab), type = "message")
    })
    observeEvent(input$drop_round, {
      n <- length(rounds()); req(n > 0)
      rv$fd_rounds <- if (n > 1) rounds()[-n] else NULL
      st$saved <- NULL
      showNotification("Last round deleted.", type = "message")
    })
    observeEvent(input$example_rounds, {
      ex <- example_fdelphi_rounds()
      sc <- fdelphi_scale("5")
      rv$fd_rounds <- lapply(names(ex$ratings), function(l)
        fdelphi_round(ex$ratings[[l]], fdelphi_run(ex$ratings[[l]], sc), sc, l, ex$factors))
      last <- ex$ratings[[length(ex$ratings)]]
      rv$fd <- list(factors = ex$factors, experts = ex$experts, ratings = last, scale = NULL)
      updateRadioButtons(session, "scale", selected = "5")
      rv$fd_res <- fdelphi_run(last, sc)
      rv$fd_res$names <- name_map(ex$factors)
      st$saved <- names(ex$ratings)[length(ex$ratings)]
      st$version <- st$version + 1
    })
    compare <- reactive({
      req(length(rounds()) > 0)
      safely_run(fdelphi_rounds_compare(rounds(), input$score_tol %||% 0.1, input$change_tol %||% 0.15))
    })
    round_names <- reactive({
      f <- do.call(rbind, lapply(rounds(), `[[`, "factors"))
      f <- f[!duplicated(f$id), ]
      name_map(f)
    })
    output$rounds_status <- renderUI({
      if (!length(rounds()))
        return(p(class = "text-muted", "No rounds saved yet. Run a round and click 'Save this run as a round',
                 or load the 3-round example."))
      cmp <- compare(); req(cmp)
      lt <- cmp$latest
      n_st <- sum(lt$stable %in% TRUE)
      if (length(rounds()) == 1)
        div(class = "alert alert-secondary py-2", "One round saved. Stability is checked from round 2 onwards.")
      else if (cmp$stable_all)
        div(class = "alert alert-success py-2",
            strong("Stable. "), sprintf("All %d factors in %s are stable, so you can stop here.",
                                        nrow(lt), utils::tail(cmp$summary$round, 1)))
      else
        div(class = "alert alert-warning py-2",
            strong("Not yet stable. "), sprintf("%d of %d factors in %s are stable. Consider another round.",
                                                n_st, nrow(lt), utils::tail(cmp$summary$round, 1)))
    })
    output$rounds_body <- renderUI({
      req(length(rounds()) > 0)
      tagList(
        h6("Rounds"), DT::DTOutput(ns("rounds_summary"), fill = FALSE),
        h6(class = "mt-3", "Latest round against the one before"), DT::DTOutput(ns("rounds_latest"), fill = FALSE),
        h6(class = "mt-3", "Score in each round"), DT::DTOutput(ns("rounds_scores"), fill = FALSE),
        plotOutput(ns("rounds_plot"), height = "480px", fill = FALSE), plot_download_ui(ns, "rounds_plot"),
        div(class = "d-flex gap-2 mt-2",
            downloadButton(ns("rounds_xlsx"), "Download round comparison (.xlsx)",
                           class = "btn-sm btn-outline-secondary")),
        hr(),
        h6("Next round"),
        p(class = "small text-muted", sprintf("Builds on %s.", utils::tail(vapply(rounds(), `[[`, "", "label"), 1))),
        div(class = "d-flex gap-3 flex-wrap align-items-end",
            selectInput(ns("carry"), "Factors to rate again",
                        c("All factors" = "all", "Accepted factors" = "accepted",
                          "Factors without consensus" = "no_consensus",
                          "Factors not yet stable" = "not_stable"), width = "240px"),
            checkboxInput(ns("prefill"), "Start the template with each expert's previous rating", FALSE)),
        div(class = "d-flex gap-2",
            downloadButton(ns("next_template"), "Next-round template (.xlsx)", class = "btn-sm btn-outline-secondary"),
            actionButton(ns("next_grid"), "Start next round in the grid", class = "btn-sm btn-outline-primary")))
    })
    output$rounds_summary <- DT::renderDT({ cmp <- compare(); req(cmp); dt_table(cmp$summary) })
    output$rounds_latest <- DT::renderDT({
      cmp <- compare(); req(cmp)
      lt <- cmp$latest
      lt <- cbind(factor = lt$factor, name = unname(round_names()[lt$factor]), lt[, -1])
      lt$stable <- ifelse(is.na(lt$stable), "first round", ifelse(lt$stable, "Yes", "No"))
      dt_table(lt) |>
        DT::formatStyle("stable", color = DT::styleEqual(c("Yes", "No"), c(col_accept, "#c0392b")),
                        fontWeight = "bold") |>
        DT::formatPercentage("pct_changed", 0)
    })
    output$rounds_scores <- DT::renderDT({
      cmp <- compare(); req(cmp)
      sc <- cmp$scores; d <- cmp$decisions
      out <- data.frame(factor = rownames(sc), name = unname(round_names()[rownames(sc)]), stringsAsFactors = FALSE)
      for (k in colnames(sc))
        out[[k]] <- ifelse(is.na(sc[, k]), "-", sprintf("%.4f (%s)", sc[, k], d[, k]))
      dt_table(out)
    })
    rounds_plot <- reactive({
      cmp <- compare(); req(cmp)
      plot_fdelphi_rounds(cmp, round_names(), utils::tail(cmp$summary$threshold, 1))
    })
    output$rounds_plot <- renderPlot(rounds_plot(), res = 96)
    plot_download_server(output, "rounds_plot", rounds_plot, "fuzzy_delphi_rounds")
    output$rounds_xlsx <- downloadHandler(
      filename = function() "fuzzy_delphi_rounds.xlsx",
      content = function(file) {
        cmp <- compare(); req(cmp)
        write_results_xlsx(rounds_tables(cmp, rounds()), file)
      })
    carry_ids <- reactive({
      last <- rounds()[[length(rounds())]]
      fdelphi_next_factors(last$result, input$carry %||% "all", compare())
    })
    output$next_template <- downloadHandler(
      filename = function() sprintf("fuzzy_delphi_%s_template.xlsx", gsub(" ", "", tolower(next_label()))),
      content = function(file) {
        ids <- carry_ids()
        if (!length(ids)) { showNotification("No factors match that choice.", type = "warning"); req(FALSE) }
        write_template_fdelphi_round(file, rounds()[[length(rounds())]], ids, next_label(), isTRUE(input$prefill))
      })
    observeEvent(input$next_grid, {
      ids <- carry_ids()
      if (!length(ids)) { showNotification("No factors match that choice.", type = "warning"); return() }
      last <- rounds()[[length(rounds())]]
      f <- last$factors[match(ids, last$factors$id), c("id", "name")]; f$id <- ids
      ex <- rownames(last$ratings)
      r <- if (isTRUE(input$prefill)) last$ratings[, ids, drop = FALSE] else
        as.data.frame(matrix("", length(ex), length(ids), dimnames = list(ex, ids)), stringsAsFactors = FALSE)
      rv$fd <- list(factors = f, experts = default_ids("E", length(ex)), ratings = r, scale = last$scale)
      rv$fd_res <- NULL
      st$saved <- NULL
      st$version <- st$version + 1
      bslib::nav_select("tabs", "Input", session = session)
      showNotification(sprintf("%s set up with %d factors. Enter the ratings, then run and save.",
                               next_label(), length(ids)), type = "message", duration = 8)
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
