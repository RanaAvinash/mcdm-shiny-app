# Interpretive Structural Modelling -----------------------------------------

#' Validate a structural self-interaction matrix (SSIM)
#'
#' Only the upper triangle is read. Allowed symbols are V (i leads to j),
#' A (j leads to i), X (both ways) and O (no relation), in any case.
#' @return Character vector of problems (empty if valid).
#' @param ssim Square matrix of V, A, X, O (upper triangle used).
#' @param label Name used in messages.
#' @export
ssim_validate <- function(ssim, label = "SSIM") {
  s <- as.matrix(ssim)
  if (nrow(s) != ncol(s)) return(sprintf("%s is not square.", label))
  if (nrow(s) < 2) return(sprintf("%s needs at least 2 factors.", label))
  errs <- character()
  n <- nrow(s)
  for (i in seq_len(n - 1)) for (j in (i + 1):n) {
    v <- toupper(trimws(as.character(s[i, j])))
    if (is.na(v) || v == "") {
      errs <- c(errs, sprintf("%s: missing entry in row %d, column %d.", label, i, j))
    } else if (!v %in% c("V", "A", "X", "O")) {
      errs <- c(errs, sprintf("%s: '%s' in row %d, column %d is not V, A, X or O.", label, v, i, j))
    }
  }
  utils::head(errs, 20)
}

#' Convert an SSIM to the initial reachability matrix
#'
#' V: (i, j) = 1, (j, i) = 0. A: (i, j) = 0, (j, i) = 1.
#' X: both 1. O: both 0. Diagonal = 1.
#' @param ssim Square matrix of V, A, X, O (upper triangle used).
#' @export
ssim_to_irm <- function(ssim) {
  s <- as.matrix(ssim)
  errs <- ssim_validate(s)
  if (length(errs)) stop(paste(errs, collapse = "\n"), call. = FALSE)
  n <- nrow(s)
  R <- diag(1L, n)
  dimnames(R) <- list(rownames(s) %||% paste0("F", 1:n), colnames(s) %||% paste0("F", 1:n))
  for (i in seq_len(n - 1)) for (j in (i + 1):n) {
    v <- toupper(trimws(as.character(s[i, j])))
    R[i, j] <- as.integer(v %in% c("V", "X"))
    R[j, i] <- as.integer(v %in% c("A", "X"))
  }
  R
}

#' Combine several experts' SSIMs into one initial reachability matrix
#'
#' Each expert's SSIM is converted to a binary matrix; a link is kept when
#' the share of experts reporting it is at least `threshold`.
#' @param ssims List of SSIMs.
#' @param threshold Minimum share of experts (default 0.5 = at least half).
#' @export
ssim_group_irm <- function(ssims, threshold = 0.5) {
  irms <- lapply(ssims, ssim_to_irm)
  share <- Reduce(`+`, irms) / length(irms)
  R <- (share >= threshold - 1e-12) * 1L
  diag(R) <- 1L
  storage.mode(R) <- "integer"
  attr(R, "share") <- share
  R
}

#' Transitive closure of a binary matrix (Warshall's algorithm)
#'
#' @param R Binary reachability matrix with 1 on the diagonal.
#' @return list(frm = final reachability matrix,
#'   transitive = logical matrix of entries added by transitivity (1*)).
#' @export
ism_closure <- function(R) {
  F <- R > 0
  n <- nrow(F)
  for (k in seq_len(n)) {
    F <- F | outer(F[, k], F[k, ], `&`)
  }
  frm <- F * 1L
  dimnames(frm) <- dimnames(R)
  list(frm = frm, transitive = (F & !(R > 0)))
}

#' Level partitioning of a final reachability matrix
#'
#' For each remaining factor, the reachability set R(i) (row) and
#' antecedent set A(i) (column) are found. Factors with
#' R(i) intersect A(i) = R(i) take the current level and are removed.
#'
#' @param frm Final reachability matrix.
#' @return list(levels = named integer vector,
#'   iterations = data frame of every iteration's sets).
#' @export
ism_levels <- function(frm) {
  n <- nrow(frm)
  ids <- rownames(frm) %||% paste0("F", 1:n)
  remaining <- seq_len(n)
  levels <- stats::setNames(rep(NA_integer_, n), ids)
  iters <- list()
  lev <- 0L
  while (length(remaining)) {
    lev <- lev + 1L
    sel <- integer()
    for (i in remaining) {
      Rs <- remaining[frm[i, remaining] > 0]
      As <- remaining[frm[remaining, i] > 0]
      Is <- intersect(Rs, As)
      top <- setequal(Is, Rs)
      if (top) sel <- c(sel, i)
      iters[[length(iters) + 1]] <- data.frame(
        iteration = lev, factor = ids[i],
        reachability = paste(ids[Rs], collapse = ", "),
        antecedent = paste(ids[As], collapse = ", "),
        intersection = paste(ids[Is], collapse = ", "),
        level = if (top) lev else NA_integer_,
        stringsAsFactors = FALSE)
    }
    if (!length(sel)) stop("Level partitioning did not converge; is the matrix transitive?")
    levels[sel] <- lev
    remaining <- setdiff(remaining, sel)
  }
  list(levels = levels, iterations = do.call(rbind, iters))
}

#' Edges of the ISM digraph
#'
#' Factors that reach each other form a cycle (strongly connected
#' component) and are drawn as mutual links. Between components only links
#' that survive transitive reduction are kept, and each is drawn between the
#' members that have a direct link in the initial reachability matrix.
#'
#' @param irm Initial reachability matrix.
#' @param frm Final reachability matrix.
#' @return Data frame: from, to, type ("direct" or "mutual").
#' @export
ism_digraph_edges <- function(irm, frm) {
  n <- nrow(frm)
  ids <- rownames(frm) %||% paste0("F", 1:n)
  mutual <- (frm > 0) & t(frm > 0)
  comp <- integer(n); cid <- 0L
  for (i in seq_len(n)) if (comp[i] == 0L) { cid <- cid + 1L; comp[mutual[i, ]] <- cid }
  # condensed reachability between components
  C <- matrix(FALSE, cid, cid)
  for (i in seq_len(n)) for (j in seq_len(n)) if (frm[i, j] > 0 && comp[i] != comp[j]) C[comp[i], comp[j]] <- TRUE
  keep <- C
  for (a in seq_len(cid)) for (b in seq_len(cid)) if (C[a, b]) {
    for (k in seq_len(cid)) if (k != a && k != b && C[a, k] && C[k, b]) { keep[a, b] <- FALSE; break }
  }
  edges <- list()
  for (i in seq_len(n)) for (j in seq_len(n)) {
    if (i == j || irm[i, j] == 0) next
    if (comp[i] == comp[j]) {
      if (i < j && irm[j, i] > 0) edges[[length(edges) + 1]] <- c(ids[i], ids[j], "mutual")
      else if (irm[j, i] == 0) edges[[length(edges) + 1]] <- c(ids[i], ids[j], "direct")
    } else if (keep[comp[i], comp[j]]) {
      edges[[length(edges) + 1]] <- c(ids[i], ids[j], "direct")
    }
  }
  if (!length(edges)) return(data.frame(from = character(), to = character(), type = character()))
  e <- as.data.frame(do.call(rbind, edges), stringsAsFactors = FALSE)
  names(e) <- c("from", "to", "type")
  e
}

#' Run a full ISM analysis
#'
#' @param ssim An SSIM, or a list of SSIMs (one per expert).
#' @param threshold Share of experts needed to keep a link (group input only).
#' @return A list with irm, frm, transitive, levels, iterations,
#'   power (driving and dependence), conical matrix and digraph edges.
#' @export
ism_run <- function(ssim, threshold = 0.5) {
  irm <- if (is.list(ssim) && !is.data.frame(ssim)) ssim_group_irm(ssim, threshold) else ssim_to_irm(ssim)
  share <- attr(irm, "share")
  attr(irm, "share") <- NULL
  cl <- ism_closure(irm)
  lv <- ism_levels(cl$frm)
  ids <- rownames(cl$frm)
  power <- data.frame(factor = ids, driving = rowSums(cl$frm), dependence = colSums(cl$frm),
                      level = lv$levels[ids], stringsAsFactors = FALSE, row.names = NULL)
  ord <- order(lv$levels, seq_along(ids))
  list(irm = irm, share = share, frm = cl$frm, transitive = cl$transitive,
       levels = lv$levels, iterations = lv$iterations, power = power,
       conical = cl$frm[ord, ord],
       edges = ism_digraph_edges(irm, cl$frm))
}

#' Format a reachability matrix for display, marking transitive links as 1*
#' @param frm Final reachability matrix.
#' @param transitive Logical matrix of transitive entries.
#' @export
frm_display <- function(frm, transitive) {
  out <- matrix(as.character(frm), nrow(frm), dimnames = dimnames(frm))
  out[transitive] <- "1*"
  out
}

#' Check ISM results for internal consistency
#' @return Character vector of failed checks (empty if all pass).
#' @param res Output of [ism_run()].
#' @export
ism_check <- function(res) {
  errs <- character()
  F <- res$frm > 0
  if (!all(diag(F))) errs <- c(errs, "Final reachability matrix is not reflexive.")
  F2 <- (F %*% F) > 0
  if (any(F2 & !F)) errs <- c(errs, "Final reachability matrix is not transitive.")
  if (any(is.na(res$levels))) errs <- c(errs, "Some factors have no level.")
  # reachability implied by the digraph must equal the FRM
  ids <- rownames(res$frm)
  g <- igraph::make_empty_graph(n = length(ids)) |> igraph::set_vertex_attr("name", value = ids)
  if (nrow(res$edges)) {
    e <- res$edges
    both <- e[e$type == "mutual", c("to", "from")]
    names(both) <- c("from", "to")
    all_e <- rbind(e[, c("from", "to")], both)
    g <- igraph::add_edges(g, as.vector(t(as.matrix(all_e))))
  }
  reach <- is.finite(igraph::distances(g, mode = "out"))
  dimnames(reach) <- list(ids, ids)
  if (any(reach != F[ids, ids])) errs <- c(errs, "Digraph reachability differs from the final reachability matrix.")
  errs
}
