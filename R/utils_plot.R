# Plotting helpers (ggplot2) -----------------------------------------------------

theme_mcdm <- function(base_size = 12) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(panel.grid.minor = ggplot2::element_blank(),
                   plot.title = ggplot2::element_text(face = "bold"),
                   plot.title.position = "plot",
                   legend.position = "bottom")
}

col_accept <- "#2a9d8f"
col_reject <- "#b0b7c3"
col_main   <- "#264653"

#' Fuzzy Delphi score chart with threshold line
#' @param result Output of [fdelphi_run()].
#' @param labels Optional named vector of factor names.
#' @export
plot_fdelphi <- function(result, labels = NULL) {
  tb <- result$table
  tb$label <- if (!is.null(labels)) paste0(tb$factor, " ", labels[tb$factor]) else tb$factor
  tb$label <- factor(tb$label, levels = tb$label[order(tb$score)])
  ggplot2::ggplot(tb, ggplot2::aes(x = score, y = label, fill = decision)) +
    ggplot2::geom_col(width = 0.7) +
    ggplot2::geom_vline(xintercept = result$settings$threshold, linetype = "dashed") +
    ggplot2::geom_text(ggplot2::aes(label = sprintf("%.3f", score)), hjust = -0.15, size = 3.3) +
    ggplot2::scale_fill_manual(values = c(Accept = col_accept, Reject = col_reject)) +
    ggplot2::scale_x_continuous(limits = c(0, 1.08), expand = c(0, 0)) +
    ggplot2::labs(x = "Defuzzified score", y = NULL, fill = NULL,
                  title = "Fuzzy Delphi screening",
                  subtitle = sprintf("Threshold = %.2f", result$settings$threshold)) +
    theme_mcdm()
}

#' Fuzzy Delphi scores across rounds
#' @param compare Output of [fdelphi_rounds_compare()].
#' @param labels Optional named vector of factor names.
#' @param threshold Acceptance threshold to draw, or NULL.
#' @export
plot_fdelphi_rounds <- function(compare, labels = NULL, threshold = NULL) {
  sc <- compare$scores
  df <- data.frame(factor = rep(rownames(sc), ncol(sc)),
                   round = factor(rep(colnames(sc), each = nrow(sc)), levels = colnames(sc)),
                   score = as.vector(sc), stringsAsFactors = FALSE)
  df <- df[!is.na(df$score), ]
  last <- apply(compare$decisions, 1, function(d) utils::tail(stats::na.omit(d), 1))
  df$decision <- factor(last[df$factor], levels = c("Accept", "Reject"))
  end <- do.call(rbind, lapply(split(df, df$factor), function(d) d[which.max(as.integer(d$round)), ]))
  end$label <- if (!is.null(labels)) paste0(end$factor, " ", labels[end$factor]) else end$factor
  p <- ggplot2::ggplot(df, ggplot2::aes(x = round, y = score, group = factor, colour = decision)) +
    ggplot2::geom_point(size = 2.2)
  if (ncol(sc) > 1) p <- p + ggplot2::geom_line(linewidth = 0.8)
  if (!is.null(threshold)) p <- p + ggplot2::geom_hline(yintercept = threshold, linetype = "dashed")
  p + ggrepel::geom_text_repel(data = end, ggplot2::aes(label = label), hjust = 0, nudge_x = 0.15,
                               direction = "y", size = 3.1, segment.colour = "#bbbbbb",
                               show.legend = FALSE, min.segment.length = 0) +
    ggplot2::scale_colour_manual(values = c(Accept = col_accept, Reject = col_reject),
                                 name = "Latest decision", drop = FALSE) +
    ggplot2::scale_x_discrete(expand = ggplot2::expansion(add = c(0.3, 1.6))) +
    ggplot2::scale_y_continuous(limits = c(0, 1)) +
    ggplot2::labs(x = NULL, y = "Defuzzified score", title = "Fuzzy Delphi scores by round",
                  subtitle = if (!is.null(threshold)) sprintf("Threshold = %.2f", threshold)) +
    theme_mcdm()
}

#' Bar chart of weights
#' @param weights Named numeric vector.
#' @param title Plot title.
#' @param lower,upper Optional lower and upper bounds for error bars.
#' @export
plot_weights <- function(weights, title = "Priority weights", lower = NULL, upper = NULL) {
  df <- data.frame(item = names(weights), w = as.numeric(weights), stringsAsFactors = FALSE)
  df$item <- factor(df$item, levels = df$item[order(df$w)])
  p <- ggplot2::ggplot(df, ggplot2::aes(x = w, y = item)) +
    ggplot2::geom_col(fill = col_main, width = 0.65)
  if (!is.null(lower) && !is.null(upper)) {
    df$lo <- lower; df$hi <- upper
    p <- p + ggplot2::geom_errorbarh(data = df, ggplot2::aes(xmin = lo, xmax = hi), height = 0.25,
                                     colour = "#e76f51")
  }
  p + ggplot2::geom_text(ggplot2::aes(label = sprintf("%.3f", w)), hjust = -0.2, size = 3.3) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = c(0, 0.15))) +
    ggplot2::labs(x = "Weight", y = NULL, title = title) +
    theme_mcdm()
}

#' Sensitivity lines: alternative scores as one criterion weight varies
#' @param sens Output of [ahp_sensitivity()].
#' @param criterion Criterion to show.
#' @param original_weight Optional weight to mark with a dashed line.
#' @export
plot_sensitivity <- function(sens, criterion, original_weight = NULL) {
  df <- sens[sens$criterion == criterion, ]
  p <- ggplot2::ggplot(df, ggplot2::aes(x = weight, y = score, colour = alternative)) +
    ggplot2::geom_line(linewidth = 1)
  if (!is.null(original_weight)) p <- p + ggplot2::geom_vline(xintercept = original_weight, linetype = "dashed")
  p + ggplot2::labs(x = paste("Weight of", criterion), y = "Global score", colour = NULL,
                    title = paste("Sensitivity to", criterion)) +
    theme_mcdm()
}

#' Node positions for a level-based digraph
#'
#' Level 1 is at the top. Within each level, nodes are ordered by the mean
#' position of their neighbours in the adjacent levels (a few barycentre
#' sweeps), which reduces edge crossings.
#'
#' @param levels Named integer vector of levels (1 = top).
#' @param edges Data frame with columns from and to.
#' @return Data frame: id, level, x, y.
#' @export
digraph_layout <- function(levels, edges) {
  ids <- names(levels)
  pos <- data.frame(id = ids, level = as.integer(levels), stringsAsFactors = FALSE)
  pos$x <- 0
  place <- function(pos) {
    for (l in unique(pos$level)) {
      k <- which(pos$level == l)
      k <- k[order(pos$order[k])]
      pos$x[k] <- seq_along(k) - (length(k) + 1) / 2
    }
    pos
  }
  pos$order <- seq_along(ids)
  pos <- place(pos)
  if (!is.null(edges) && nrow(edges)) {
    nb <- lapply(ids, function(i) unique(c(edges$to[edges$from == i], edges$from[edges$to == i])))
    names(nb) <- ids
    for (it in 1:6) {
      for (l in sort(unique(pos$level))) {
        k <- which(pos$level == l)
        bc <- vapply(k, function(i) {
          n <- nb[[ids[i]]]
          n <- n[pos$level[match(n, ids)] != l]
          if (length(n)) mean(pos$x[match(n, ids)]) else pos$x[i]
        }, numeric(1))
        pos$order[k] <- rank(bc + seq_along(k) * 1e-6)
        pos <- place(pos)
      }
    }
  }
  pos$x <- pos$x * 1.6
  pos$y <- -pos$level * 1.7
  pos[, c("id", "level", "x", "y")]
}

#' Level-based digraph for ISM and TISM
#'
#' @param levels Named integer vector of levels (1 = top).
#' @param edges Data frame with from, to, type and optionally no.
#' @param labels Optional named character vector of factor names.
#' @param numbered If TRUE, edges carry their number (for TISM).
#' @param title Plot title.
#' @export
plot_digraph <- function(levels, edges, labels = NULL, numbered = FALSE, title = "ISM digraph") {
  ids <- names(levels)
  nl <- max(levels)
  pos <- digraph_layout(levels, edges)
  pos$label <- if (!is.null(labels)) {
    nm <- labels[ids]; nm[is.na(nm)] <- ""
    ifelse(nzchar(nm), paste0(ids, "\n", strwrap_vec(nm, 18)), ids)
  } else ids

  p <- ggplot2::ggplot()
  if (nrow(edges)) {
    e <- edges
    e$x <- pos$x[match(e$from, pos$id)]; e$y <- pos$y[match(e$from, pos$id)]
    e$xend <- pos$x[match(e$to, pos$id)]; e$yend <- pos$y[match(e$to, pos$id)]
    shrink <- function(x, y, xe, ye, r = 0.5) {
      d <- sqrt((xe - x)^2 + (ye - y)^2); d[d == 0] <- 1
      list(x = x + (xe - x) * r / d, y = y + (ye - y) * r / d,
           xe = xe - (xe - x) * r / d, ye = ye - (ye - y) * r / d)
    }
    s <- shrink(e$x, e$y, e$xend, e$yend)
    e$x <- s$x; e$y <- s$y; e$xend <- s$xe; e$yend <- s$ye
    same <- e$y == e$yend
    arrow_one <- grid::arrow(length = grid::unit(2.5, "mm"), type = "closed")
    arrow_two <- grid::arrow(length = grid::unit(2.5, "mm"), type = "closed", ends = "both")
    e$lty <- ifelse(e$type == "transitive", "dashed", "solid")
    curved <- same | e$type == "transitive"
    for (tp in c("direct", "transitive", "mutual")) {
      sub <- e[e$type == tp & !curved, , drop = FALSE]
      if (nrow(sub)) p <- p + ggplot2::geom_segment(data = sub,
        ggplot2::aes(x = x, y = y, xend = xend, yend = yend), linetype = sub$lty[1],
        arrow = if (tp == "mutual") arrow_two else arrow_one, colour = "grey30")
      sub <- e[e$type == tp & curved, , drop = FALSE]
      if (nrow(sub)) p <- p + ggplot2::geom_curve(data = sub,
        ggplot2::aes(x = x, y = y, xend = xend, yend = yend), linetype = sub$lty[1],
        curvature = if (tp == "transitive") 0.3 else -0.35,
        arrow = if (tp == "mutual") arrow_two else arrow_one, colour = "grey30")
    }
    if (numbered && "no" %in% names(e)) {
      e$mx <- (e$x + e$xend) / 2 + ifelse(same, 0, ifelse(e$type == "transitive", 0.32, 0.08))
      e$my <- (e$y + e$yend) / 2 + ifelse(same, 0.3, 0)
      p <- p + ggplot2::geom_label(data = e, ggplot2::aes(x = mx, y = my, label = no),
                                   size = 2.8, label.size = 0, fill = "#fff3cd", colour = "grey15")
    }
  }
  p + ggplot2::geom_label(data = pos, ggplot2::aes(x = x, y = y, label = label),
                          size = 3.4, label.padding = grid::unit(0.35, "lines"),
                          fill = "#e9f2f9", colour = col_main) +
    ggplot2::scale_y_continuous(breaks = -(1:nl) * 1.7, labels = paste("Level", 1:nl),
                                expand = ggplot2::expansion(add = 0.7)) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(add = 0.9)) +
    ggplot2::labs(title = title, x = NULL, y = NULL) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(panel.grid = ggplot2::element_blank(), axis.text.x = ggplot2::element_blank(),
                   plot.title = ggplot2::element_text(face = "bold"), plot.title.position = "plot")
}

strwrap_vec <- function(x, width) {
  vapply(x, function(s) paste(strwrap(s, width), collapse = "\n"), character(1), USE.NAMES = FALSE)
}

#' MICMAC driving vs dependence plot
#' @param mm Output of [micmac_run()].
#' @param labels Optional named vector of factor names.
#' @export
plot_micmac <- function(mm, labels = NULL) {
  n <- nrow(mm)
  cut <- n / 2
  mm$label <- if (!is.null(labels)) {
    nm <- labels[mm$factor]; nm[is.na(nm)] <- ""
    ifelse(nzchar(nm), paste0(mm$factor, " ", nm), mm$factor)
  } else mm$factor
  quad <- data.frame(x = c(cut / 2, cut + cut / 2, cut + cut / 2, cut / 2) + 0.5,
                     y = c(cut / 2, cut / 2, cut + cut / 2, cut + cut / 2) + 0.5,
                     txt = c("I. Autonomous", "II. Dependent", "III. Linkage", "IV. Independent"))
  quad$y <- c(0.6, 0.6, n + 0.4, n + 0.4)
  ggplot2::ggplot(mm, ggplot2::aes(x = dependence, y = driving)) +
    ggplot2::geom_hline(yintercept = cut, colour = "grey50") +
    ggplot2::geom_vline(xintercept = cut, colour = "grey50") +
    ggplot2::geom_text(data = quad, ggplot2::aes(x = x, y = y, label = txt),
                       colour = "grey45", fontface = "bold", size = 3.6) +
    ggplot2::geom_point(ggplot2::aes(colour = cluster), size = 3) +
    ggrepel::geom_text_repel(ggplot2::aes(label = label), size = 3.2, max.overlaps = 50,
                             min.segment.length = 0) +
    ggplot2::scale_x_continuous(limits = c(0, n + 0.5), breaks = 0:n) +
    ggplot2::scale_y_continuous(limits = c(0, n + 0.5), breaks = 0:n) +
    ggplot2::scale_colour_manual(values = c("I. Autonomous" = "#8d99ae", "II. Dependent" = "#e9c46a",
                                            "III. Linkage" = "#e76f51",
                                            "IV. Independent (driving)" = "#2a9d8f")) +
    ggplot2::coord_equal() +
    ggplot2::labs(x = "Dependence power", y = "Driving power", colour = NULL,
                  title = "MICMAC analysis") +
    theme_mcdm()
}
