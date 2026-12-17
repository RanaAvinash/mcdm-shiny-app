# Excel templates, file input and result export -------------------------------

header_style <- function() openxlsx::createStyle(textDecoration = "bold", fgFill = "#DCE6F1",
                                                 border = "Bottom")
auto_style <- function() openxlsx::createStyle(fgFill = "#EEEEEE", fontColour = "#888888")
input_style <- function() openxlsx::createStyle(fgFill = "#FFF9E6", border = "TopBottomLeftRight",
                                                borderColour = "#DDDDDD")

add_instructions <- function(wb, lines) {
  openxlsx::addWorksheet(wb, "Instructions")
  openxlsx::writeData(wb, "Instructions", data.frame(Instructions = lines))
  openxlsx::addStyle(wb, "Instructions", header_style(), rows = 1, cols = 1)
  openxlsx::setColWidths(wb, "Instructions", 1, 110)
}

add_table_sheet <- function(wb, name, df) {
  openxlsx::addWorksheet(wb, name)
  openxlsx::writeData(wb, name, df)
  openxlsx::addStyle(wb, name, header_style(), rows = 1, cols = seq_len(ncol(df)), gridExpand = TRUE)
  openxlsx::setColWidths(wb, name, seq_len(ncol(df)), "auto")
}

# write a square matrix sheet whose upper triangle is to be filled in
add_matrix_sheet <- function(wb, name, ids, values = NULL, upper_only = TRUE, diag_value = "1") {
  n <- length(ids)
  m <- matrix("", n, n)
  if (!is.null(values)) m[] <- as.character(values)
  diag(m) <- diag_value
  if (upper_only) m[lower.tri(m)] <- "auto"
  df <- data.frame(id = ids, m, stringsAsFactors = FALSE, check.names = FALSE)
  names(df) <- c("", ids)
  openxlsx::addWorksheet(wb, name)
  openxlsx::writeData(wb, name, df)
  openxlsx::addStyle(wb, name, header_style(), rows = 1, cols = 1:(n + 1), gridExpand = TRUE)
  openxlsx::addStyle(wb, name, header_style(), rows = 2:(n + 1), cols = 1, gridExpand = TRUE)
  for (i in seq_len(n)) for (j in seq_len(n)) {
    st <- if (i == j || (upper_only && i > j)) auto_style() else input_style()
    openxlsx::addStyle(wb, name, st, rows = i + 1, cols = j + 1)
  }
  openxlsx::setColWidths(wb, name, 1:(n + 1), 9)
}

# read a matrix sheet written by add_matrix_sheet()
read_matrix_sheet <- function(path, sheet) {
  d <- readxl::read_excel(path, sheet = sheet, col_types = "text", .name_repair = "minimal")
  ids <- as.character(d[[1]])
  m <- as.matrix(d[, -1, drop = FALSE])
  m[m %in% c("auto", "-")] <- NA
  dimnames(m) <- list(ids, names(d)[-1])
  if (!identical(rownames(m), colnames(m)))
    stop(sprintf("Sheet '%s': row and column ids must match.", sheet), call. = FALSE)
  m
}

read_id_sheet <- function(path, sheet) {
  d <- as.data.frame(readxl::read_excel(path, sheet = sheet, col_types = "text"))
  names(d) <- tolower(names(d))
  if (!all(c("id", "name") %in% names(d)))
    stop(sprintf("Sheet '%s' needs columns 'id' and 'name'.", sheet), call. = FALSE)
  d <- d[!is.na(d$id) & nzchar(trimws(d$id)), c("id", "name")]
  d$id <- trimws(d$id); d$name[is.na(d$name)] <- ""
  if (any(duplicated(d$id))) stop(sprintf("Sheet '%s' has duplicate ids.", sheet), call. = FALSE)
  d
}

# Fuzzy Delphi -------------------------------------------------------------------

#' Write a Fuzzy Delphi input template
#' @param path Output .xlsx path.
#' @param factors,experts Data frames with columns id and name.
#' @param scale Linguistic scale.
#' @export
write_template_fdelphi <- function(path, factors, experts, scale = fdelphi_scale("5")) {
  wb <- openxlsx::createWorkbook()
  add_instructions(wb, c(
    "Fuzzy Delphi template.",
    "1. List factors in the 'factors' sheet (id, name) and experts in 'experts'.",
    "2. In 'ratings', give one row per expert and one column per factor id.",
    "3. Enter a scale code (1, 2, ...) or the exact label from the 'scale' sheet.",
    "4. You may edit the 'scale' sheet; keep l <= m <= u on every row."))
  add_table_sheet(wb, "factors", factors[, c("id", "name")])
  add_table_sheet(wb, "experts", experts[, c("id", "name")])
  add_table_sheet(wb, "scale", scale)
  ratings <- data.frame(expert = experts$id, matrix("", nrow(experts), nrow(factors)),
                        stringsAsFactors = FALSE)
  names(ratings) <- c("expert", factors$id)
  add_table_sheet(wb, "ratings", ratings)
  openxlsx::addStyle(wb, "ratings", input_style(), rows = 1 + seq_len(nrow(experts)),
                     cols = 1 + seq_len(nrow(factors)), gridExpand = TRUE)
  openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
  invisible(path)
}

#' Read a filled Fuzzy Delphi template
#' @return list(factors, ratings, scale)
#' @param path Path to the .xlsx file.
#' @export
read_fdelphi <- function(path) {
  sh <- readxl::excel_sheets(path)
  if (!"ratings" %in% sh) stop("The workbook has no 'ratings' sheet.", call. = FALSE)
  r <- as.data.frame(readxl::read_excel(path, sheet = "ratings", col_types = "text"),
                     check.names = FALSE)
  if (ncol(r) < 2) stop("'ratings' needs an expert column and at least one factor column.", call. = FALSE)
  experts <- as.character(r[[1]])
  r <- r[!is.na(experts) & nzchar(experts), , drop = FALSE]
  rownames(r) <- r[[1]]
  r <- r[, -1, drop = FALSE]
  factors <- if ("factors" %in% sh) read_id_sheet(path, "factors") else data.frame(id = names(r), name = "")
  scale <- NULL
  if ("scale" %in% sh) {
    scale <- as.data.frame(readxl::read_excel(path, sheet = "scale"))
    names(scale) <- tolower(names(scale))
    scale <- scale[!is.na(scale$code), c("code", "label", "l", "m", "u")]
  }
  list(factors = factors, ratings = r, scale = scale)
}

#' Write a next-round Fuzzy Delphi template with group feedback
#'
#' The workbook has the same 'ratings' sheet as [write_template_fdelphi()],
#' so it is read back with [read_fdelphi()]. It adds a 'feedback' sheet with
#' the group result of the last round and a 'previous_ratings' sheet with
#' each expert's own earlier rating, for the experts to see before they rate
#' again.
#'
#' @param path Output .xlsx path.
#' @param round The last round, made with [fdelphi_round()].
#' @param factor_ids Factors to rate in the next round.
#' @param next_label Label of the next round, such as "Round 2".
#' @param prefill If TRUE, the ratings sheet starts with each expert's
#'   previous rating instead of blank cells.
#' @export
write_template_fdelphi_round <- function(path, round, factor_ids, next_label = "Next round",
                                         prefill = FALSE) {
  if (!length(factor_ids)) stop("No factors to carry into the next round.", call. = FALSE)
  res <- round$result
  fac <- round$factors
  fac <- fac[match(factor_ids, fac$id), c("id", "name")]
  fac$id <- factor_ids; fac$name[is.na(fac$name)] <- ""
  experts <- rownames(round$ratings)
  wb <- openxlsx::createWorkbook()
  add_instructions(wb, c(
    sprintf("Fuzzy Delphi template for %s.", next_label),
    sprintf("The 'feedback' sheet shows the group result of %s; 'previous_ratings' shows each expert's own earlier rating.", round$label),
    "Send each expert the feedback and their own row of 'previous_ratings', and ask them to rate again.",
    "In 'ratings', give one row per expert and one column per factor id.",
    "Enter a scale code (1, 2, ...) or the exact label from the 'scale' sheet. Keep the scale unchanged between rounds."))
  add_table_sheet(wb, "factors", fac)
  add_table_sheet(wb, "experts", data.frame(id = experts, name = "", stringsAsFactors = FALSE))
  add_table_sheet(wb, "scale", round$scale)
  tb <- res$table[match(factor_ids, res$table$factor), ]
  fb <- data.frame(factor = factor_ids, name = fac$name,
                   group_l = round(tb$l, 4), group_m = round(tb$m, 4), group_u = round(tb$u, 4),
                   score = round(tb$score, 4), threshold = res$settings$threshold,
                   decision = tb$decision, experts_agreeing = sprintf("%.0f%%", 100 * tb$pct_agree),
                   stringsAsFactors = FALSE)
  names(fb)[names(fb) == "decision"] <- paste("decision in", round$label)
  add_table_sheet(wb, "feedback", fb)
  prev <- as.matrix(round$ratings)[, factor_ids, drop = FALSE]
  prev_df <- data.frame(expert = experts, prev, stringsAsFactors = FALSE, check.names = FALSE)
  add_table_sheet(wb, "previous_ratings", prev_df)
  ratings <- data.frame(expert = experts,
                        if (prefill) prev else matrix("", length(experts), length(factor_ids)),
                        stringsAsFactors = FALSE, check.names = FALSE)
  names(ratings) <- c("expert", factor_ids)
  add_table_sheet(wb, "ratings", ratings)
  openxlsx::addStyle(wb, "ratings", input_style(), rows = 1 + seq_along(experts),
                     cols = 1 + seq_along(factor_ids), gridExpand = TRUE)
  openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
  invisible(path)
}

#' Fuzzy Delphi round comparison as a list of tables
#' @param compare Output of [fdelphi_rounds_compare()].
#' @param rounds The rounds that were compared.
#' @keywords internal
rounds_tables <- function(compare, rounds) {
  sc <- data.frame(factor = rownames(compare$scores), compare$scores, check.names = FALSE,
                   stringsAsFactors = FALSE)
  dc <- data.frame(factor = rownames(compare$decisions), compare$decisions, check.names = FALSE,
                   stringsAsFactors = FALSE)
  out <- list(rounds = compare$summary, latest = compare$latest, scores = sc, decisions = dc,
              changes = compare$changes,
              stability_rule = data.frame(setting = c("score_tol", "change_tol"),
                                          value = c(compare$settings$score_tol, compare$settings$change_tol)))
  for (r in rounds) {
    nm <- substr(gsub("[^A-Za-z0-9]", "", r$label), 1, 20)
    out[[paste0("ratings_", nm)]] <- data.frame(expert = rownames(r$ratings), r$ratings,
                                                check.names = FALSE, stringsAsFactors = FALSE)
  }
  out
}

# AHP / Fuzzy AHP ----------------------------------------------------------------

#' Leaves of an AHP hierarchy
#'
#' A criterion with two or more sub-criteria is replaced by its
#' sub-criteria; any other criterion is a leaf itself.
#'
#' @param criteria Data frame with column id.
#' @param subcriteria Optional data frame with columns id and parent.
#' @return list(leaves = character vector of leaf ids,
#'   with_subs = criteria ids that have sub-criteria,
#'   subs = named list of sub-criterion ids by criterion).
#' @export
ahp_leaves <- function(criteria, subcriteria = NULL) {
  subs <- list()
  if (!is.null(subcriteria) && nrow(subcriteria)) {
    for (cid in criteria$id) {
      k <- subcriteria$id[subcriteria$parent %in% cid]
      if (length(k) >= 2) subs[[cid]] <- k
    }
  }
  leaves <- unlist(lapply(criteria$id, function(cid) if (!is.null(subs[[cid]])) subs[[cid]] else cid))
  list(leaves = unname(leaves), with_subs = names(subs), subs = subs)
}

#' Check sub-criteria definitions
#' @param criteria Data frame with column id.
#' @param subcriteria Data frame with columns id, name and parent.
#' @return Character vector of problems.
#' @export
validate_subcriteria <- function(criteria, subcriteria) {
  if (is.null(subcriteria) || !nrow(subcriteria)) return(character())
  errs <- character()
  bad <- subcriteria$id[!subcriteria$parent %in% criteria$id]
  if (length(bad)) errs <- c(errs, sprintf("Sub-criterion %s has no valid parent criterion.", bad))
  n <- table(factor(subcriteria$parent, levels = criteria$id))
  one <- names(n)[n == 1]
  if (length(one)) errs <- c(errs, sprintf("Criterion %s has only one sub-criterion; add another or remove it.", one))
  dup <- intersect(subcriteria$id, criteria$id)
  if (length(dup) || any(duplicated(subcriteria$id)))
    errs <- c(errs, "Sub-criterion ids must be unique and different from criterion ids.")
  errs
}

#' Write an AHP / Fuzzy AHP input template
#'
#' One sheet per expert for the criteria ("E1_criteria"), one per expert and
#' criterion with sub-criteria ("E1_sub_C2"), and, if alternatives are given,
#' one per expert and leaf of the hierarchy ("E1_C1", "E1_C2.1").
#' @param path Output .xlsx path.
#' @param criteria,experts Data frames with columns id and name.
#' @param alternatives Optional data frame with columns id and name.
#' @param subcriteria Optional data frame with columns id, name and parent.
#' @export
write_template_ahp <- function(path, criteria, experts, alternatives = NULL, subcriteria = NULL) {
  wb <- openxlsx::createWorkbook()
  add_instructions(wb, c(
    "AHP / Fuzzy AHP template.",
    "Fill only the yellow upper-triangle cells. Grey cells are filled automatically.",
    "Cell (row i, column j) = how much more important row i is than column j.",
    "Use Saaty values 1-9, or fractions 1/2 ... 1/9 when column j is more important.",
    "Sheet 'E1_criteria' compares criteria for expert E1.",
    "Sheet 'E1_sub_C2' compares the sub-criteria of criterion C2 (only for criteria that have sub-criteria).",
    "Sheet 'E1_C1' compares alternatives under C1; with sub-criteria, under each sub-criterion (e.g. 'E1_C2.1').",
    "Keep sheet names and ids unchanged."))
  add_table_sheet(wb, "criteria", criteria[, c("id", "name")])
  has_sub <- !is.null(subcriteria) && nrow(subcriteria)
  if (has_sub) add_table_sheet(wb, "subcriteria", subcriteria[, c("id", "name", "parent")])
  if (!is.null(alternatives) && nrow(alternatives)) add_table_sheet(wb, "alternatives", alternatives[, c("id", "name")])
  add_table_sheet(wb, "experts", experts[, c("id", "name")])
  h <- ahp_leaves(criteria, subcriteria)
  for (e in experts$id) {
    add_matrix_sheet(wb, substr(paste0(e, "_criteria"), 1, 31), criteria$id)
    for (cid in h$with_subs) add_matrix_sheet(wb, substr(paste0(e, "_sub_", cid), 1, 31), h$subs[[cid]])
    if (!is.null(alternatives) && nrow(alternatives)) for (lf in h$leaves) {
      add_matrix_sheet(wb, substr(paste0(e, "_", lf), 1, 31), alternatives$id)
    }
  }
  openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
  invisible(path)
}

#' Read a filled AHP / Fuzzy AHP template
#' @return list(criteria, subcriteria, alternatives, experts, crit_mats,
#'   sub_mats, alt_mats)
#' @param path Path to the .xlsx file.
#' @export
read_ahp <- function(path) {
  sh <- readxl::excel_sheets(path)
  if (!"criteria" %in% sh) stop("The workbook has no 'criteria' sheet.", call. = FALSE)
  criteria <- read_id_sheet(path, "criteria")
  subcriteria <- NULL
  if ("subcriteria" %in% sh) {
    d <- as.data.frame(readxl::read_excel(path, sheet = "subcriteria", col_types = "text"))
    names(d) <- tolower(names(d))
    if (!all(c("id", "name", "parent") %in% names(d)))
      stop("Sheet 'subcriteria' needs columns 'id', 'name' and 'parent'.", call. = FALSE)
    d <- d[!is.na(d$id) & nzchar(trimws(d$id)), c("id", "name", "parent")]
    d$id <- trimws(d$id); d$parent <- trimws(d$parent); d$name[is.na(d$name)] <- ""
    errs <- validate_subcriteria(criteria, d)
    if (length(errs)) stop(paste(errs, collapse = "\n"), call. = FALSE)
    subcriteria <- d
  }
  alternatives <- if ("alternatives" %in% sh) read_id_sheet(path, "alternatives") else NULL
  ex_sheets <- grep("_criteria$", sh, value = TRUE)
  if (!length(ex_sheets)) stop("No expert sheets named like 'E1_criteria' were found.", call. = FALSE)
  experts <- sub("_criteria$", "", ex_sheets)
  crit_mats <- stats::setNames(lapply(ex_sheets, function(s) read_matrix_sheet(path, s)), experts)
  need <- function(s) {
    s <- substr(s, 1, 31)
    if (!s %in% sh) stop(sprintf("Missing sheet '%s'.", s), call. = FALSE)
    read_matrix_sheet(path, s)
  }
  h <- ahp_leaves(criteria, subcriteria)
  sub_mats <- list()
  for (cid in h$with_subs)
    sub_mats[[cid]] <- stats::setNames(lapply(experts, function(e) need(paste0(e, "_sub_", cid))), experts)
  alt_mats <- NULL
  if (!is.null(alternatives)) {
    alt_mats <- list()
    for (lf in h$leaves)
      alt_mats[[lf]] <- stats::setNames(lapply(experts, function(e) need(paste0(e, "_", lf))), experts)
  }
  list(criteria = criteria, subcriteria = subcriteria, alternatives = alternatives,
       experts = data.frame(id = experts, name = "", stringsAsFactors = FALSE),
       crit_mats = crit_mats, sub_mats = sub_mats, alt_mats = alt_mats)
}

# ISM / TISM ---------------------------------------------------------------------

#' Write an ISM / TISM SSIM template (one SSIM sheet per expert)
#' @param path Output .xlsx path.
#' @param factors,experts Data frames with columns id and name.
#' @export
write_template_ism <- function(path, factors, experts) {
  wb <- openxlsx::createWorkbook()
  add_instructions(wb, c(
    "ISM / TISM template.",
    "Fill the yellow upper-triangle cells of each 'SSIM_<expert>' sheet with V, A, X or O:",
    "V = row factor i influences column factor j;  A = j influences i;",
    "X = they influence each other;  O = no relation.",
    "With several experts, a link is kept when enough experts report it (set the share in the app)."))
  add_table_sheet(wb, "factors", factors[, c("id", "name")])
  add_table_sheet(wb, "experts", experts[, c("id", "name")])
  for (e in experts$id) add_matrix_sheet(wb, substr(paste0("SSIM_", e), 1, 31), factors$id, diag_value = "-")
  openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
  invisible(path)
}

#' Read a filled ISM / TISM template
#' @return list(factors, ssims)
#' @param path Path to the .xlsx file.
#' @export
read_ism <- function(path) {
  sh <- readxl::excel_sheets(path)
  ss <- grep("^SSIM", sh, value = TRUE)
  if (!length(ss)) stop("No sheets named like 'SSIM_E1' were found.", call. = FALSE)
  ssims <- stats::setNames(lapply(ss, function(s) read_matrix_sheet(path, s)), sub("^SSIM_?", "", ss))
  factors <- if ("factors" %in% sh) read_id_sheet(path, "factors") else
    data.frame(id = rownames(ssims[[1]]), name = "", stringsAsFactors = FALSE)
  list(factors = factors, ssims = ssims)
}

#' Write the TISM interpretation template for a computed ISM
#' @param path Output .xlsx path.
#' @param links Output of [tism_links()].
#' @export
write_template_tism <- function(path, links) {
  wb <- openxlsx::createWorkbook()
  add_instructions(wb, c(
    "TISM interpretation template.",
    "For each link, write how 'from' influences 'to' in the 'interpretation' column.",
    "Set keep = Y for direct links (default) and for transitive links you consider significant."))
  df <- links
  df$keep <- ifelse(df$keep, "Y", "N")
  add_table_sheet(wb, "interpretation", df)
  openxlsx::setColWidths(wb, "interpretation", 5, 70)
  openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
  invisible(path)
}

#' Read a filled TISM interpretation sheet
#' @param path Path to the .xlsx file.
#' @export
read_tism <- function(path) {
  d <- as.data.frame(readxl::read_excel(path, sheet = "interpretation", col_types = "text"))
  names(d) <- tolower(names(d))
  if (!all(c("from", "to") %in% names(d))) stop("'interpretation' needs 'from' and 'to' columns.", call. = FALSE)
  d
}

# Results export -----------------------------------------------------------------

#' Write a list of tables and matrices to one Excel workbook
#'
#' @param tables Named list of data frames or matrices.
#' @param path Output .xlsx path.
#' @export
write_results_xlsx <- function(tables, path) {
  wb <- openxlsx::createWorkbook()
  used <- character()
  for (nm in names(tables)) {
    x <- tables[[nm]]
    if (is.null(x)) next
    sheet <- make.unique(c(used, substr(gsub("[][*?/\\\\:]", "", nm), 1, 31)))[length(used) + 1]
    used <- c(used, sheet)
    openxlsx::addWorksheet(wb, sheet)
    if (is.matrix(x)) {
      openxlsx::writeData(wb, sheet, as.data.frame(x, stringsAsFactors = FALSE), rowNames = TRUE)
    } else {
      openxlsx::writeData(wb, sheet, x)
    }
    openxlsx::addStyle(wb, sheet, header_style(), rows = 1, cols = 1:(ncol(as.data.frame(x)) + 1), gridExpand = TRUE)
  }
  openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
  invisible(path)
}

#' Round numeric columns of a data frame for display
#' @keywords internal
round_df <- function(df, digits = 4) {
  df <- as.data.frame(df)
  for (k in names(df)) if (is.numeric(df[[k]])) df[[k]] <- round(df[[k]], digits)
  df
}
