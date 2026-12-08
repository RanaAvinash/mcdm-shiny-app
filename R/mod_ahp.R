# AHP and Fuzzy AHP module ------------------------------------------------------------
#
# One module serves both tabs: `fuzzy = TRUE` switches the computation to
# Fuzzy AHP and adds the fuzzy-specific outputs.

mod_ahp_ui <- function(id, fuzzy = FALSE) {
  ns <- NS(id)
  method_input <- if (fuzzy) {
    radioButtons(ns("method"), "Weighting method",
                 c("Buckley (geometric mean)" = "buckley", "Chang (extent analysis)" = "chang"))
  } else {
    tagList(
      radioButtons(ns("method"), "Weighting method",
                   c("Eigenvector" = "eigen", "Row geometric mean" = "geometric")),
      radioButtons(ns("aggregation"), "Group aggregation",
                   c("Aggregate judgements (AIJ)" = "AIJ", "Aggregate priorities (AIP)" = "AIP")))
  }
  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 330,
      h5("Data"),
      div(class = "d-flex gap-2 flex-wrap",
          actionButton(ns("example"), "Load example", class = "btn-sm btn-outline-primary"),
          downloadButton(ns("template"), "Template", class = "btn-sm btn-outline-secondary")),
      fileInput(ns("upload"), "Upload filled template (.xlsx)", accept = ".xlsx"),
      div(class = "d-flex gap-2",
          numericInput(ns("n_crit"), "Criteria", 4, 2, 15, width = "33%"),
          numericInput(ns("n_alt"), "Alternatives", 3, 0, 15, width = "33%"),
          numericInput(ns("n_exp"), "Experts", 1, 1, 50, width = "33%")),
      div(class = "d-flex gap-2 flex-wrap",
          actionButton(ns("resize"), "Set up blank matrices", class = "btn-sm btn-outline-secondary"),
          actionButton(ns("use_fd"), "Use Fuzzy Delphi factors", class = "btn-sm btn-outline-secondary"),
          if (fuzzy) actionButton(ns("copy_ahp"), "Copy inputs from AHP tab", class = "btn-sm btn-outline-secondary")),
      h6(class = "mt-2", "Sub-criteria"),
      div(class = "d-flex gap-2",
          selectInput(ns("sub_parent"), "Under criterion", NULL, width = "60%"),
          numericInput(ns("sub_n"), "How many", 2, 1, 15, width = "40%")),
      div(class = "d-flex gap-2 flex-wrap",
          actionButton(ns("add_sub"), "Add sub-criteria", class = "btn-sm btn-outline-secondary"),
          actionButton(ns("clear_sub"), "Remove all", class = "btn-sm btn-outline-secondary")),
      hr(),
      h5("Settings"),
      method_input,
      actionButton(ns("run"), if (fuzzy) "Run Fuzzy AHP" else "Run AHP", class = "btn-primary w-100")
    ),
    bslib::navset_card_tab(
      id = ns("tabs"),
      bslib::nav_panel("Input",
        bslib::layout_columns(col_widths = c(3, 3, 3, 3),
          div(h6("Criteria"), rhandsontable::rHandsontableOutput(ns("criteria"))),
          div(h6("Sub-criteria (optional)"), rhandsontable::rHandsontableOutput(ns("subcriteria")),
              p(class = "small text-muted mt-1", "Add them with the buttons on the left. A criterion needs 2 or more.")),
          div(h6("Alternatives (optional)"), rhandsontable::rHandsontableOutput(ns("alternatives"))),
          div(h6("Experts"), rhandsontable::rHandsontableOutput(ns("experts")))),
        hr(),
        bslib::layout_columns(col_widths = c(3, 9),
          div(selectInput(ns("sel_expert"), "Expert", NULL),
              selectInput(ns("sel_matrix"), "Matrix", NULL),
              help_card(
                p("Fill the white upper-triangle cells. Cell (row i, column j) says how much more important
                   row i is than column j: 1 equal, 3 moderate, 5 strong, 7 very strong, 9 extreme.
                   Use 1/3, 1/5 ... when column j is more important."))),
          div(rhandsontable::rHandsontableOutput(ns("matrix")),
              uiOutput(ns("live_cr"))))),
      bslib::nav_panel("Weights",
        uiOutput(ns("summary")),
        bslib::layout_columns(col_widths = c(6, 6),
          div(DT::DTOutput(ns("weights"), fill = FALSE), uiOutput(ns("hint")),
              uiOutput(ns("sub_block"))),
          div(plotOutput(ns("weights_plot"), height = "380px", fill = FALSE), plot_download_ui(ns, "weights_plot"))),
        downloadButton(ns("xlsx"), "Download results (.xlsx)", class = "btn-sm btn-outline-secondary mt-2")),
      bslib::nav_panel("Consistency",
        h6("Criteria matrix, per expert"), DT::DTOutput(ns("cons_expert"), fill = FALSE),
        uiOutput(ns("cons_sub_block")),
        h6(class = "mt-3", "Alternatives matrices (aggregated)"), DT::DTOutput(ns("cons_alt"), fill = FALSE),
        h6(class = "mt-3", "Aggregated criteria matrix"), DT::DTOutput(ns("agg_matrix"), fill = FALSE)),
      bslib::nav_panel("Ranking",
        bslib::layout_columns(col_widths = c(5, 7),
          div(DT::DTOutput(ns("ranking"), fill = FALSE),
              h6(class = "mt-3", "Local weights of alternatives (columns are leaves of the hierarchy)"),
              DT::DTOutput(ns("local"), fill = FALSE)),
          div(plotOutput(ns("rank_plot"), height = "380px", fill = FALSE), plot_download_ui(ns, "rank_plot")))),
      bslib::nav_panel("Sensitivity",
        selectInput(ns("sens_crit"), "Vary the weight of", NULL),
        plotOutput(ns("sens_plot"), height = "420px", fill = FALSE), plot_download_ui(ns, "sens_plot")),
      if (fuzzy) bslib::nav_panel("Fuzzy details",
        h6("Aggregated fuzzy matrix (l, m, u)"), DT::DTOutput(ns("fuzzy_matrix"), fill = FALSE),
        h6(class = "mt-3", "Fuzzy AHP vs crisp AHP weights"), DT::DTOutput(ns("compare"), fill = FALSE)),
      bslib::nav_panel("Method",
        help_card(if (fuzzy) tagList(
          p("Each Saaty judgement k is mapped to a triangular fuzzy number (1 = (1,1,1), 3 = (2,3,4),
             5 = (4,5,6), 7 = (6,7,8), 9 = (9,9,9); even values in between). Reciprocals use (1/u, 1/m, 1/l).
             Experts are combined by the fuzzy geometric mean."),
          p("Buckley: fuzzy row geometric means r_i, fuzzy weights w_i = r_i x (sum r)^-1,
             defuzzified by centre of area and normalised."),
          p("Chang: synthetic extents S_i, degree of possibility V(S_i >= S_k), d(A_i) = min V,
             normalised. Chang's method can give a criterion zero weight; the app warns when this happens."),
          p("Consistency is checked with Saaty's CR on the aggregated middle-value matrix."))
        else tagList(
          p("Weights are the normalised principal eigenvector (or row geometric means) of each pairwise matrix."),
          p("CI = (lambda_max - n) / (n - 1), CR = CI / RI with Saaty's random index. CR <= 0.10 is acceptable."),
          p("Experts are combined by the geometric mean of their judgements (AIJ) or of their priorities (AIP).
             Global scores multiply each alternative's local weight by the criterion weight and sum over criteria.")))))
  )
}

mod_ahp_server <- function(id, rv, fuzzy = FALSE) {
  moduleServer(id, function(input, output, session) {
    key_in <- if (fuzzy) "fahp_in" else "ahp_in"
    key_res <- if (fuzzy) "fahp_res" else "ahp_res"
    st <- reactiveValues(version = 0, mversion = 0)
    observeEvent(rv$reload, {
      st$version <- st$version + 1; st$mversion <- st$mversion + 1
      x <- rv[[key_in]]
      if (!is.null(x)) {
        updateNumericInput(session, "n_crit", value = nrow(x$criteria))
        updateNumericInput(session, "n_alt", value = nrow(x$alternatives))
        updateNumericInput(session, "n_exp", value = nrow(x$experts))
      }
    }, ignoreInit = TRUE)

    empty_sub <- function() data.frame(id = character(), name = character(), parent = character(),
                                       stringsAsFactors = FALSE)
    blank <- function(nc, na, ne, crit = NULL, alts = NULL, exps = NULL) {
      crit <- crit %||% default_ids("C", nc)
      alts <- alts %||% (if (na > 0) default_ids("A", na) else default_ids("A", 0))
      exps <- exps %||% default_ids("E", ne)
      list(criteria = crit, subcriteria = empty_sub(), alternatives = alts, experts = exps,
           crit_mats = list(), sub_mats = list(), alt_mats = list())
    }
    # keep every matrix in step with the current ids
    conform <- function(x) {
      if (is.null(x$subcriteria)) x$subcriteria <- empty_sub()
      x$subcriteria <- x$subcriteria[x$subcriteria$parent %in% x$criteria$id, , drop = FALSE]
      h <- ahp_leaves(x$criteria, x$subcriteria)
      cm <- list()
      for (e in x$experts$id) cm[[e]] <- reshape_square(x$crit_mats[[e]], x$criteria$id)
      sm <- list()
      for (c in h$with_subs) {
        sm[[c]] <- list()
        for (e in x$experts$id) sm[[c]][[e]] <- reshape_square(x$sub_mats[[c]][[e]], h$subs[[c]])
      }
      am <- list()
      if (nrow(x$alternatives) >= 2) for (lf in h$leaves) {
        am[[lf]] <- list()
        for (e in x$experts$id) am[[lf]][[e]] <- reshape_square(x$alt_mats[[lf]][[e]], x$alternatives$id)
      }
      x$crit_mats <- cm; x$sub_mats <- sm; x$alt_mats <- am
      x
    }
    set_input <- function(x) {
      rv[[key_in]] <- conform(x)
      st$version <- st$version + 1
      st$mversion <- st$mversion + 1
      updateNumericInput(session, "n_crit", value = nrow(x$criteria))
      updateNumericInput(session, "n_alt", value = nrow(x$alternatives))
      updateNumericInput(session, "n_exp", value = nrow(x$experts))
    }
    observe({ if (is.null(rv[[key_in]])) isolate(set_input(blank(4, 3, 1))) })

    observeEvent(input$example, set_input(example_ahp()))
    observeEvent(input$resize, {
      old <- rv[[key_in]]
      x <- blank(input$n_crit, input$n_alt, input$n_exp)
      x$subcriteria <- old$subcriteria
      x$crit_mats <- old$crit_mats; x$sub_mats <- old$sub_mats; x$alt_mats <- old$alt_mats
      set_input(x)
    })
    observeEvent(input$add_sub, {
      x <- rv[[key_in]]
      cid <- input$sub_parent
      req(cid %in% x$criteria$id, input$sub_n >= 1)
      have <- x$subcriteria$id[x$subcriteria$parent == cid]
      k <- length(have) + seq_len(input$sub_n)
      ids <- paste0(cid, ".", k)
      while (any(ids %in% c(x$subcriteria$id, x$criteria$id))) { k <- k + input$sub_n; ids <- paste0(cid, ".", k) }
      x$subcriteria <- rbind(x$subcriteria, data.frame(id = ids, name = "", parent = cid, stringsAsFactors = FALSE))
      set_input(x)
      if (length(have) + input$sub_n == 1)
        showNotification("A criterion needs at least 2 sub-criteria; add one more.", type = "warning")
    })
    observeEvent(input$clear_sub, {
      x <- rv[[key_in]]
      x$subcriteria <- empty_sub(); x$sub_mats <- list()
      set_input(x)
    })
    observeEvent(input$use_fd, {
      f <- rv$shared_factors
      if (is.null(f) || nrow(f) < 2) {
        showNotification("Run Fuzzy Delphi and send at least 2 accepted factors first.", type = "warning")
        return()
      }
      if (nrow(f) > 15) showNotification("AHP supports at most 15 criteria; the first 15 are used.", type = "warning")
      f <- utils::head(f, 15)
      old <- rv[[key_in]]
      set_input(blank(0, 0, 0, crit = f, alts = old$alternatives, exps = old$experts))
    })
    if (fuzzy) observeEvent(input$copy_ahp, {
      if (is.null(rv$ahp_in)) return()
      set_input(rv$ahp_in)
      showNotification("Inputs copied from the AHP tab.", type = "message")
    })
    observeEvent(input$upload, {
      x <- safely_run(read_ahp(input$upload$datapath))
      req(x)
      if (is.null(x$alternatives)) x$alternatives <- default_ids("A", 0)
      x$alt_mats <- x$alt_mats %||% list()
      set_input(x)
      showNotification("Template loaded.", type = "message")
    })
    output$template <- downloadHandler(
      filename = function() if (fuzzy) "fuzzy_ahp_template.xlsx" else "ahp_template.xlsx",
      content = function(file) {
        x <- rv[[key_in]]
        write_template_ahp(file, x$criteria, x$experts, if (nrow(x$alternatives) >= 2) x$alternatives,
                           x$subcriteria)
      })

    # id tables -----------------------------------------------------------------
    output$criteria <- rhandsontable::renderRHandsontable({ st$version; hot_idname(isolate(rv[[key_in]]$criteria)) })
    output$alternatives <- rhandsontable::renderRHandsontable({ st$version; hot_idname(isolate(rv[[key_in]]$alternatives)) })
    output$experts <- rhandsontable::renderRHandsontable({ st$version; hot_idname(isolate(rv[[key_in]]$experts)) })
    output$subcriteria <- rhandsontable::renderRHandsontable({
      st$version
      x <- isolate(rv[[key_in]])
      hot_subcriteria(x$subcriteria, x$criteria$id)
    })
    for (part in c("criteria", "alternatives", "experts")) local({
      p <- part
      observeEvent(input[[p]], {
        d <- read_idname(input[[p]])
        x <- rv[[key_in]]
        if (is.null(d) || nrow(d) != nrow(x[[p]])) return()
        changed_ids <- !identical(d$id, x[[p]]$id)
        if (changed_ids && any(duplicated(d$id))) { notify_errors("Ids must be unique."); return() }
        if (changed_ids) {
          x <- ahp_rename(x, p, x[[p]]$id, d$id)
          x[[p]] <- d
          set_input(x)
        } else {
          x[[p]] <- d
          rv[[key_in]] <- x
        }
      })
    })
    observeEvent(input$subcriteria, {
      m <- hot_data(input$subcriteria)
      x <- rv[[key_in]]
      d <- if (is.null(m)) empty_sub() else
        data.frame(id = trimws(m[, 1]), name = ifelse(is.na(m[, 2]), "", m[, 2]),
                   parent = trimws(m[, 3]), stringsAsFactors = FALSE)
      d <- d[!is.na(d$id) & nzchar(d$id), , drop = FALSE]
      old <- x$subcriteria
      if (identical(d, old)) return()
      if (nrow(d) == nrow(old) && identical(d$parent, old$parent) && !identical(d$id, old$id)) {
        if (any(duplicated(c(d$id, x$criteria$id)))) { notify_errors("Ids must be unique."); return() }
        x <- ahp_rename(x, "subcriteria", old$id, d$id)
      }
      structural <- !identical(d$id, old$id) || !identical(d$parent, old$parent)
      x$subcriteria <- d
      if (structural) set_input(x) else rv[[key_in]] <- x
    })

    # matrix editor -----------------------------------------------------------------
    observe({
      st$version
      x <- rv[[key_in]]; req(x)
      h <- ahp_leaves(x$criteria, x$subcriteria)
      updateSelectInput(session, "sel_expert", choices = x$experts$id,
                        selected = isolate(if (isTRUE(input$sel_expert %in% x$experts$id)) input$sel_expert))
      ch <- c("Criteria" = "criteria")
      if (length(h$with_subs)) ch <- c(ch, stats::setNames(paste0("sub:", h$with_subs), paste("Sub-criteria of", h$with_subs)))
      if (nrow(x$alternatives) >= 2) ch <- c(ch, stats::setNames(paste0("alt:", h$leaves), paste("Alternatives under", h$leaves)))
      updateSelectInput(session, "sel_matrix", choices = ch,
                        selected = isolate(if (isTRUE(input$sel_matrix %in% ch)) input$sel_matrix))
      updateSelectInput(session, "sens_crit", choices = x$criteria$id)
      updateSelectInput(session, "sub_parent", choices = x$criteria$id,
                        selected = isolate(if (isTRUE(input$sub_parent %in% x$criteria$id)) input$sub_parent))
    })
    get_mat <- function(x, sel, e) {
      if (identical(sel, "criteria")) return(x$crit_mats[[e]])
      key <- sub("^(sub|alt):", "", sel)
      if (startsWith(sel, "sub:")) x$sub_mats[[key]][[e]] else x$alt_mats[[key]][[e]]
    }
    set_mat <- function(x, sel, e, m) {
      key <- sub("^(sub|alt):", "", sel)
      if (identical(sel, "criteria")) x$crit_mats[[e]] <- m
      else if (startsWith(sel, "sub:")) x$sub_mats[[key]][[e]] <- m
      else x$alt_mats[[key]][[e]] <- m
      x
    }
    output$matrix <- rhandsontable::renderRHandsontable({
      st$mversion
      req(input$sel_expert, input$sel_matrix)
      x <- isolate(rv[[key_in]])
      m <- get_mat(x, input$sel_matrix, input$sel_expert)
      req(!is.null(m))
      hot_square(m, "ahp")
    })
    observeEvent(input$matrix, {
      x <- rv[[key_in]]
      old <- get_mat(x, input$sel_matrix, input$sel_expert)
      req(!is.null(old))
      m <- read_square(input$matrix, rownames(old))
      req(!is.null(m), input$sel_expert)
      rv[[key_in]] <- set_mat(x, input$sel_matrix, input$sel_expert, m)
    })
    output$live_cr <- renderUI({
      x <- rv[[key_in]]; req(x, input$sel_expert, input$sel_matrix)
      m <- get_mat(x, input$sel_matrix, input$sel_expert); req(!is.null(m))
      A <- ahp_complete(m)
      errs <- ahp_validate(A)
      if (length(errs)) return(div(class = "small text-muted mt-2",
                                   sprintf("%d cell(s) still to fill or fix.", length(errs))))
      r <- ahp_weights(A)
      ok <- r$CR <= 0.1
      div(class = paste("small mt-2", if (ok) "text-success" else "text-danger"),
          sprintf("CR = %.3f %s", r$CR, if (ok) "(acceptable)" else "(above 0.10: please revise)"),
          if (!ok) {
            h <- ahp_inconsistency_hint(A, r$weights)
            span(class = "text-body", sprintf(" | Most inconsistent: %s vs %s = %s, consider %s.",
                                              h$row, h$col, h$current, h$suggested))
          })
    })

    # run -------------------------------------------------------------------------------
    observeEvent(input$run, {
      x <- rv[[key_in]]
      if (notify_errors(validate_subcriteria(x$criteria, x$subcriteria))) return()
      alts <- if (nrow(x$alternatives) >= 2) x$alt_mats else NULL
      subs <- if (length(x$sub_mats)) x$sub_mats else NULL
      res <- safely_run(if (fuzzy) fahp_run(x$crit_mats, alts, method = input$method, subcriteria = subs)
                        else ahp_run(x$crit_mats, alts, aggregation = input$aggregation, method = input$method,
                                     subcriteria = subs))
      req(res)
      res$names <- c(name_map(x$criteria), name_map(x$subcriteria))
      res$alt_names <- name_map(x$alternatives)
      rv[[key_res]] <- res
      bslib::nav_select("tabs", "Weights", session = session)
      if (fuzzy && length(res$zero_weights))
        showNotification(sprintf("Chang's method gave zero weight to %s. Consider Buckley's method.",
                                 paste(res$zero_weights, collapse = ", ")), type = "warning", duration = 10)
    })

    res <- reactive(rv[[key_res]])
    cr_of <- function(r) if (fuzzy) r$consistency$CR else r$criteria$CR
    output$summary <- renderUI({
      r <- res(); req(r)
      cw <- r$criteria_weights
      top <- names(cw)[which.max(cw)]
      cr <- cr_of(r)
      div(class = "mb-2",
          strong(sprintf("Top criterion: %s (%.3f)", top, max(cw))),
          span(class = if (cr <= 0.1) "text-success" else "text-danger",
               sprintf(" | aggregated CR = %.3f", cr)),
          if (!is.null(r$ranking)) span(sprintf(" | best alternative: %s", r$ranking$alternative[1])))
    })
    output$weights <- DT::renderDT({
      r <- res(); req(r)
      if (fuzzy) {
        d <- r$criteria
        names(d) <- c("criterion", "l", "m", "u", if (r$method == "chang") "d" else "crisp", "weight")
      } else {
        d <- data.frame(criterion = names(r$criteria_weights), weight = r$criteria_weights)
      }
      d <- cbind(d[1], name = unname(r$names[d[[1]]]), d[-1])
      d$rank <- rank(-d$weight, ties.method = "min")
      dt_table(d)
    })
    output$hint <- renderUI({
      r <- res(); req(r, !fuzzy, !is.null(r$hint))
      h <- r$hint
      div(class = "alert alert-warning small mt-2",
          sprintf("The aggregated criteria matrix is inconsistent. The judgement %s vs %s (%s) deviates most; a value near %s would be consistent with the weights.",
                  h$row, h$col, h$current, h$suggested))
    })
    weights_plot <- reactive({
      r <- res(); req(r)
      if (fuzzy && r$method == "buckley") {
        s <- sum(r$criteria$crisp)
        plot_weights(r$criteria_weights, "Criteria weights (fuzzy range shown)",
                     r$criteria$l, r$criteria$u)
      } else plot_weights(r$criteria_weights, "Criteria weights")
    })
    output$weights_plot <- renderPlot(weights_plot(), res = 96)
    plot_download_server(output, "weights_plot", weights_plot, "criteria_weights", 8, 5)

    output$cons_expert <- DT::renderDT({
      r <- res(); req(r)
      if (fuzzy) {
        x <- rv[[key_in]]
        d <- do.call(rbind, lapply(names(x$crit_mats), function(e) {
          w <- ahp_weights(ahp_complete(x$crit_mats[[e]]))
          data.frame(expert = e, lambda_max = w$lambda_max, CI = w$CI, CR = w$CR)
        }))
      } else d <- r$per_expert
      d$status <- ifelse(d$CR <= 0.1, "OK", "Revise")
      dt_table(d) |> DT::formatStyle("status", color = DT::styleEqual(c("OK", "Revise"), c(col_accept, "#d62828")))
    })
    output$cons_alt <- DT::renderDT({
      r <- res(); req(r, !is.null(r$alt_consistency))
      d <- r$alt_consistency
      d$status <- ifelse(d$CR <= 0.1, "OK", "Revise")
      dt_table(d)
    })
    output$agg_matrix <- DT::renderDT({
      r <- res(); req(r)
      dt_matrix(if (fuzzy) r$fuzzy_matrix$m else r$criteria_matrix)
    })
    output$ranking <- DT::renderDT({
      r <- res(); req(r, !is.null(r$ranking))
      d <- r$ranking
      d <- cbind(d[1], name = unname(r$alt_names[d$alternative]), d[-1])
      dt_table(d)
    })
    output$local <- DT::renderDT({
      r <- res(); req(r, !is.null(r$alt_local))
      dt_matrix(if (!is.null(r$alt_local_leaf)) r$alt_local_leaf else r$alt_local)
    })
    output$sub_block <- renderUI({
      r <- res(); req(r, !is.null(r$subcriteria))
      ns <- session$ns
      tagList(h6(class = "mt-3", "Sub-criteria weights"),
              p(class = "small text-muted", "Global weight = criterion weight x local weight."),
              DT::DTOutput(ns("sub_weights"), fill = FALSE))
    })
    output$sub_weights <- DT::renderDT({
      r <- res(); req(r, !is.null(r$subcriteria))
      d <- r$subcriteria
      d <- cbind(d[1:2], name = unname(r$names[d$subcriterion]), d[-(1:2)])
      dt_table(d)
    })
    output$cons_sub_block <- renderUI({
      r <- res(); req(r, !is.null(r$sub_consistency))
      tagList(h6(class = "mt-3", "Sub-criteria matrices (aggregated)"),
              DT::DTOutput(session$ns("cons_sub"), fill = FALSE))
    })
    output$cons_sub <- DT::renderDT({
      r <- res(); req(r, !is.null(r$sub_consistency))
      d <- r$sub_consistency
      d$status <- ifelse(d$CR <= 0.1, "OK", "Revise")
      dt_table(d)
    })
    rank_plot <- reactive({ r <- res(); req(r, !is.null(r$global)); plot_weights(r$global, "Global scores of alternatives") })
    output$rank_plot <- renderPlot(rank_plot(), res = 96)
    plot_download_server(output, "rank_plot", rank_plot, "alternative_scores", 8, 5)
    sens_plot <- reactive({
      r <- res(); req(r, !is.null(r$alt_local), input$sens_crit %in% names(r$criteria_weights))
      s <- ahp_sensitivity(r$criteria_weights, r$alt_local)
      plot_sensitivity(s, input$sens_crit, r$criteria_weights[[input$sens_crit]])
    })
    output$sens_plot <- renderPlot(sens_plot(), res = 96)
    plot_download_server(output, "sens_plot", sens_plot, "sensitivity", 8, 5)

    if (fuzzy) {
      output$fuzzy_matrix <- DT::renderDT({
        r <- res(); req(r)
        F <- r$fuzzy_matrix
        m <- matrix(fmt_tfn(F$l, F$m, F$u), nrow(F$m), dimnames = dimnames(F$m))
        dt_matrix(m)
      })
      output$compare <- DT::renderDT({ r <- res(); req(r); dt_table(r$comparison) })
    }

    output$xlsx <- downloadHandler(
      filename = function() if (fuzzy) "fuzzy_ahp_results.xlsx" else "ahp_results.xlsx",
      content = function(file) {
        r <- res(); req(r)
        write_results_xlsx(results_tables_ahp(r, fuzzy), file)
      })
  })
}

#' Collect AHP / Fuzzy AHP results as a list of tables for export
#' @keywords internal
results_tables_ahp <- function(r, fuzzy = FALSE) {
  if (fuzzy) {
    F <- r$fuzzy_matrix
    list(criteria_weights = r$criteria, consistency = r$consistency,
         comparison = r$comparison,
         fuzzy_matrix = matrix(fmt_tfn(F$l, F$m, F$u), nrow(F$m), dimnames = dimnames(F$m)),
         subcriteria = r$subcriteria, sub_consistency = r$sub_consistency,
         alt_local = r$alt_local_leaf %||% r$alt_local, alt_consistency = r$alt_consistency, ranking = r$ranking)
  } else {
    list(criteria_weights = data.frame(criterion = names(r$criteria_weights), weight = r$criteria_weights),
         consistency = data.frame(lambda_max = r$criteria$lambda_max, CI = r$criteria$CI,
                                  RI = r$criteria$RI, CR = r$criteria$CR),
         per_expert = r$per_expert, criteria_matrix = r$criteria_matrix,
         subcriteria = r$subcriteria, sub_consistency = r$sub_consistency,
         alt_local = r$alt_local_leaf %||% r$alt_local, alt_consistency = r$alt_consistency, ranking = r$ranking)
  }
}

#' Rename ids everywhere in an AHP input
#' @keywords internal
ahp_rename <- function(x, part, old, new) {
  map <- stats::setNames(new, old)
  ren <- function(v) { if (is.null(v)) return(v); k <- v %in% old; v[k] <- map[v[k]]; v }
  rdim <- function(m) { dimnames(m) <- list(ren(rownames(m)), ren(colnames(m))); m }
  if (part == "criteria") {
    x$crit_mats <- lapply(x$crit_mats, rdim)
    names(x$sub_mats) <- ren(names(x$sub_mats))
    x$subcriteria$parent <- ren(x$subcriteria$parent)
    names(x$alt_mats) <- ren(names(x$alt_mats))
  } else if (part == "subcriteria") {
    x$sub_mats <- lapply(x$sub_mats, function(l) lapply(l, rdim))
    names(x$alt_mats) <- ren(names(x$alt_mats))
  } else if (part == "alternatives") {
    x$alt_mats <- lapply(x$alt_mats, function(l) lapply(l, rdim))
  } else if (part == "experts") {
    names(x$crit_mats) <- ren(names(x$crit_mats))
    x$sub_mats <- lapply(x$sub_mats, function(l) { names(l) <- ren(names(l)); l })
    x$alt_mats <- lapply(x$alt_mats, function(l) { names(l) <- ren(names(l)); l })
  }
  x
}
