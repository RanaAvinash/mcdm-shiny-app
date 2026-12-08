# Shared UI and server helpers ---------------------------------------------------

#' Read the raw cell data of an rhandsontable input as a character matrix
#'
#' Avoids rhandsontable::hot_to_r(), which fails on columns that are
#' entirely empty.
#' @keywords internal
hot_data <- function(x) {
  rows <- x$data
  if (is.null(rows) || !length(rows)) return(NULL)
  m <- do.call(rbind, lapply(rows, function(r) vapply(r, function(v) {
    if (is.null(v) || length(v) == 0) NA_character_ else as.character(v)[1]
  }, character(1))))
  if (!is.null(x$params$colHeaders)) colnames(m) <- unlist(x$params$colHeaders)
  m
}

#' Editable id/name table
#' @keywords internal
hot_idname <- function(df, height = NULL) {
  df <- as.data.frame(df, stringsAsFactors = FALSE)[, c("id", "name")]
  rhandsontable::rhandsontable(df, rowHeaders = NULL, stretchH = "all", height = height,
                               useTypes = FALSE) |>
    rhandsontable::hot_cols(colWidths = c(70, 300)) |>
    rhandsontable::hot_context_menu(allowColEdit = FALSE)
}

#' Editable sub-criteria table (id, name, parent criterion)
#' @keywords internal
hot_subcriteria <- function(df, parents) {
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  if (is.null(df) || !nrow(df)) df <- data.frame(id = character(), name = character(), parent = character())
  df <- df[, c("id", "name", "parent")]
  rhandsontable::rhandsontable(df, rowHeaders = NULL, stretchH = "all", useTypes = FALSE) |>
    rhandsontable::hot_col("parent", type = "dropdown", source = parents) |>
    rhandsontable::hot_cols(colWidths = c(55, 110, 60)) |>
    rhandsontable::hot_context_menu(allowColEdit = FALSE)
}

#' Read an id/name table back from rhandsontable
#' @keywords internal
read_idname <- function(x) {
  if (is.null(x)) return(NULL)
  m <- hot_data(x)
  if (is.null(m)) return(data.frame(id = character(), name = character()))
  df <- data.frame(id = m[, 1], name = if (ncol(m) > 1) m[, 2] else "", stringsAsFactors = FALSE)
  df$id <- trimws(as.character(df$id))
  df$name <- as.character(df$name); df$name[is.na(df$name)] <- ""
  df[!is.na(df$id) & nzchar(df$id), , drop = FALSE]
}

#' Editable square matrix with the lower triangle locked
#'
#' @param m Character matrix with dimnames.
#' @param type "ahp" (free text such as 3 or 1/3) or "ssim" (V/A/X/O dropdown).
#' @param labels Optional names shown as row headers next to the ids.
#' @keywords internal
hot_square <- function(m, type = c("ahp", "ssim")) {
  type <- match.arg(type)
  n <- nrow(m)
  m <- as.matrix(m)
  m[is.na(m)] <- ""
  if (type == "ahp") {
    m[lower.tri(m)] <- ""
    diag(m) <- "1"
  } else {
    m[lower.tri(m)] <- ""
    diag(m) <- "-"
  }
  df <- as.data.frame(m, stringsAsFactors = FALSE)
  names(df) <- colnames(m)
  h <- rhandsontable::rhandsontable(df, rowHeaders = rownames(m), useTypes = FALSE,
                                    rowHeaderWidth = 60)
  if (type == "ssim") {
    h <- rhandsontable::hot_cols(h, type = "dropdown", source = c("V", "A", "X", "O"),
                                 colWidths = 52, halign = "htCenter")
  } else {
    h <- rhandsontable::hot_cols(h, colWidths = 60, halign = "htCenter")
  }
  for (i in seq_len(n)) for (j in seq_len(i)) {
    h <- rhandsontable::hot_cell(h, i, j, readOnly = TRUE)
  }
  rhandsontable::hot_context_menu(h, allowRowEdit = FALSE, allowColEdit = FALSE)
}

#' Read a square matrix back from rhandsontable
#' @keywords internal
read_square <- function(x, ids) {
  if (is.null(x)) return(NULL)
  m <- hot_data(x)
  if (is.null(m)) return(NULL)
  if (nrow(m) != length(ids) || ncol(m) != length(ids)) return(NULL)
  m <- matrix(as.character(m), nrow(m))
  dimnames(m) <- list(ids, ids)
  m[!upper.tri(m)] <- NA
  m[!is.na(m) & !nzchar(trimws(m))] <- NA
  m
}

#' Resize or rename a square input matrix while keeping existing entries
#' @keywords internal
reshape_square <- function(m, ids) {
  out <- matrix(NA_character_, length(ids), length(ids), dimnames = list(ids, ids))
  if (!is.null(m)) {
    keep <- intersect(ids, rownames(m))
    if (length(keep)) out[keep, keep] <- m[keep, keep]
  }
  out[!upper.tri(out)] <- NA
  out
}

#' Data table with sensible defaults
#' @keywords internal
dt_table <- function(df, digits = 4, page = 25) {
  df <- round_df(df, digits)
  DT::datatable(df, rownames = FALSE, class = "compact stripe", fillContainer = FALSE,
                options = list(pageLength = page, dom = if (nrow(df) > page) "tip" else "t",
                               scrollX = TRUE))
}

#' Matrix as a data table with row names
#' @keywords internal
dt_matrix <- function(m, digits = 4) {
  df <- as.data.frame(m, stringsAsFactors = FALSE)
  for (k in names(df)) if (is.numeric(df[[k]])) df[[k]] <- round(df[[k]], digits)
  DT::datatable(df, rownames = TRUE, class = "compact cell-border", fillContainer = FALSE,
                options = list(dom = "t", paging = FALSE, ordering = FALSE, scrollX = TRUE))
}

#' Buttons to download a plot as PNG, SVG and PDF
#' @keywords internal
plot_download_ui <- function(ns, id) {
  div(class = "d-flex gap-2 mt-2",
      downloadButton(ns(paste0(id, "_png")), "PNG", class = "btn-sm btn-outline-secondary"),
      downloadButton(ns(paste0(id, "_svg")), "SVG", class = "btn-sm btn-outline-secondary"),
      downloadButton(ns(paste0(id, "_pdf")), "PDF", class = "btn-sm btn-outline-secondary"))
}

#' Server side of [plot_download_ui()]
#' @keywords internal
plot_download_server <- function(output, id, plot_fun, name, width = 9, height = 6) {
  for (ext in c("png", "svg", "pdf")) local({
    e <- ext
    output[[paste0(id, "_", e)]] <- downloadHandler(
      filename = function() paste0(name, ".", e),
      content = function(file) {
        p <- plot_fun()
        req(p)
        if (e == "svg" && !requireNamespace("svglite", quietly = TRUE))
          stop("Install the 'svglite' package to export SVG.")
        ggplot2::ggsave(file, p, width = width, height = height, dpi = 300, device = e)
      })
  })
}

#' Show validation problems in a notification
#' @keywords internal
notify_errors <- function(errs, title = "Please fix the input") {
  if (!length(errs)) return(invisible(FALSE))
  showNotification(HTML(paste0("<b>", title, "</b><br>", paste(utils::head(errs, 8), collapse = "<br>"),
                               if (length(errs) > 8) sprintf("<br>... and %d more", length(errs) - 8) else "")),
                   type = "error", duration = 10)
  invisible(TRUE)
}

#' Run an expression and show any error as a notification
#' @keywords internal
safely_run <- function(expr) {
  tryCatch(expr, error = function(e) {
    notify_errors(strsplit(conditionMessage(e), "\n")[[1]], "Could not run the analysis")
    NULL
  })
}

#' Default ids such as F1..Fn
#' @keywords internal
default_ids <- function(prefix, n, names = NULL) {
  if (n < 1) return(data.frame(id = character(), name = character(), stringsAsFactors = FALSE))
  data.frame(id = paste0(prefix, seq_len(n)),
             name = if (is.null(names)) rep("", n) else names, stringsAsFactors = FALSE)
}

#' Named vector of factor names, for labelling plots
#' @keywords internal
name_map <- function(df) {
  if (is.null(df) || !nrow(df)) return(NULL)
  stats::setNames(as.character(df$name), df$id)
}

#' A small help card
#' @keywords internal
help_card <- function(...) {
  bslib::card(class = "border-0 bg-light", bslib::card_body(class = "small", ...))
}
