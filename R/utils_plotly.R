# Interactive digraph (plotly) ---------------------------------------------------

#' Interactive level-based digraph for ISM and TISM
#'
#' Same layout as [plot_digraph()], drawn with plotly: hover over a factor to
#' see its name, level and powers, hover over the dot on a link to see its
#' number and interpretation, and zoom or pan to explore large models. The
#' camera button saves an image. Use [plot_digraph()] for publication figures.
#'
#' @param levels Named integer vector of levels (1 = top).
#' @param edges Data frame with from, to, type and optionally no and
#'   interpretation.
#' @param labels Optional named character vector of factor names.
#' @param power Optional data frame with factor, driving and dependence.
#' @param title Plot title.
#' @return A plotly htmlwidget.
#' @export
plotly_digraph <- function(levels, edges, labels = NULL, power = NULL, title = "ISM digraph") {
  ids <- names(levels)
  pos <- digraph_layout(levels, edges)
  nm <- if (!is.null(labels)) labels[ids] else rep("", length(ids))
  nm[is.na(nm)] <- ""
  box <- ifelse(nzchar(nm), paste0("<b>", ids, "</b><br>", wrap_html(nm, 18)), paste0("<b>", ids, "</b>"))
  hover <- paste0("<b>", ids, "</b>", ifelse(nzchar(nm), paste0(" ", nm), ""), "<br>Level ", pos$level)
  if (!is.null(power)) {
    k <- match(ids, power$factor)
    hover <- paste0(hover, "<br>Driving power ", power$driving[k], " | Dependence power ", power$dependence[k])
  }

  ann <- list()
  # links: arrow annotations from tail (ax, ay) to head (x, y)
  mid <- NULL
  if (!is.null(edges) && nrow(edges)) {
    e <- edges
    if (!"no" %in% names(e)) e$no <- seq_len(nrow(e))
    if (!"interpretation" %in% names(e)) e$interpretation <- ""
    e$interpretation[is.na(e$interpretation)] <- ""
    fx <- pos$x[match(e$from, pos$id)]; fy <- pos$y[match(e$from, pos$id)]
    tx <- pos$x[match(e$to, pos$id)]; ty <- pos$y[match(e$to, pos$id)]
    col <- ifelse(e$type == "transitive", "#e76f51", "#444444")
    for (r in seq_len(nrow(e))) {
      ann[[length(ann) + 1]] <- list(
        x = tx[r], y = ty[r], ax = fx[r], ay = fy[r], xref = "x", yref = "y", axref = "x", ayref = "y",
        text = "", showarrow = TRUE, arrowhead = 2, arrowsize = 1.2, arrowwidth = 1.4,
        arrowside = if (e$type[r] == "mutual") "end+start" else "end",
        arrowcolor = col[r], standoff = 28, startstandoff = 28)
    }
    mid <- data.frame(x = (fx + tx) / 2, y = (fy + ty) / 2,
                      text = paste0("<b>Link ", e$no, "</b>: ", e$from,
                                    ifelse(e$type == "mutual", " <-> ", " -> "), e$to,
                                    " (", e$type, ")",
                                    ifelse(nzchar(e$interpretation),
                                           paste0("<br>", wrap_html(e$interpretation, 60)), "")),
                      no = e$no, stringsAsFactors = FALSE)
  }
  for (i in seq_along(ids)) {
    ann[[length(ann) + 1]] <- list(
      x = pos$x[i], y = pos$y[i], xref = "x", yref = "y", text = box[i], showarrow = FALSE,
      bgcolor = "#e9f2f9", bordercolor = "#264653", borderwidth = 1, borderpad = 6,
      font = list(size = 12, color = "#264653"), captureevents = TRUE, hovertext = hover[i])
  }

  nl <- max(pos$level)
  p <- plotly::plot_ly(type = "scatter", mode = "markers")
  p <- plotly::add_trace(p, x = pos$x, y = pos$y, type = "scatter", mode = "markers",
                         marker = list(size = 1, opacity = 0), hoverinfo = "text", text = hover,
                         showlegend = FALSE, name = "factors")
  if (!is.null(mid)) {
    p <- plotly::add_trace(p, x = mid$x, y = mid$y, type = "scatter", mode = "markers+text",
                           marker = list(size = 16, color = "#fff3cd", line = list(color = "#c9a227", width = 1)),
                           text = mid$no, textfont = list(size = 9), hoverinfo = "text",
                           hovertext = mid$text, showlegend = FALSE, name = "links")
  }
  p <- plotly::layout(p, title = list(text = title, x = 0.02),
    annotations = ann, hovermode = "closest", dragmode = "pan",
    xaxis = list(visible = FALSE, range = range(pos$x) + c(-1.4, 1.4)),
    yaxis = list(tickvals = -(1:nl) * 1.7, ticktext = paste("Level", 1:nl), zeroline = FALSE,
                 showgrid = FALSE, range = c(-nl * 1.7 - 1, -0.7)),
    margin = list(l = 70, r = 20, t = 50, b = 20), plot_bgcolor = "white")
  plotly::config(p, displaylogo = FALSE, scrollZoom = TRUE,
                 toImageButtonOptions = list(format = "png", filename = "digraph", scale = 3),
                 modeBarButtonsToRemove = c("lasso2d", "select2d"))
}

wrap_html <- function(x, width) {
  vapply(x, function(s) paste(strwrap(s, width), collapse = "<br>"), character(1), USE.NAMES = FALSE)
}
