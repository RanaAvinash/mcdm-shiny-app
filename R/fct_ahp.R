# Analytic Hierarchy Process --------------------------------------------------

#' Saaty's random consistency index
#'
#' Values for n = 1 to 15 (Saaty, 1980).
#' @param n Matrix size.
#' @export
ahp_ri <- function(n) {
  ri <- c(0, 0, 0.58, 0.90, 1.12, 1.24, 1.32, 1.41, 1.45, 1.49,
          1.51, 1.48, 1.56, 1.57, 1.59)
  if (n < 1) stop("n must be at least 1.")
  if (n > length(ri)) stop("The random index is tabulated up to n = 15.")
  ri[n]
}

#' Allowed values on the Saaty 1-9 scale
#' @export
saaty_values <- function() sort(c(1 / (9:2), 1:9))

#' Parse a judgement written as a number or a fraction such as "1/3"
#' @keywords internal
parse_judgement <- function(x) {
  if (is.numeric(x)) return(as.numeric(x))
  x <- trimws(as.character(x))
  out <- rep(NA_real_, length(x))
  for (k in seq_along(x)) {
    v <- x[k]
    if (is.na(v) || v == "") next
    if (grepl("^[0-9.]+\\s*/\\s*[0-9.]+$", v)) {
      p <- as.numeric(strsplit(v, "/")[[1]])
      out[k] <- p[1] / p[2]
    } else {
      out[k] <- suppressWarnings(as.numeric(v))
    }
  }
  out
}

#' Format a judgement as an integer or a fraction "1/k"
#' @keywords internal
format_judgement <- function(x, digits = 3) {
  vapply(x, function(v) {
    if (is.na(v)) return("")
    if (abs(v - round(v)) < 1e-9) return(as.character(round(v)))
    inv <- 1 / v
    if (abs(inv - round(inv)) < 1e-9) return(paste0("1/", round(inv)))
    format(round(v, digits), nsmall = 0)
  }, character(1))
}

#' Build a full reciprocal matrix from the upper triangle
#'
#' Cells below the diagonal are replaced by reciprocals of the upper
#' triangle, and the diagonal is set to 1. If an upper cell is empty but its
#' lower mirror is filled, the reciprocal of the lower cell is used.
#'
#' @param A A square matrix (numbers or strings such as "1/3").
#' @return A numeric reciprocal matrix.
#' @export
ahp_complete <- function(A) {
  nm <- dimnames(A)
  A <- matrix(parse_judgement(as.vector(as.matrix(A))), nrow(A), dimnames = nm)
  n <- nrow(A)
  for (i in seq_len(n)) {
    A[i, i] <- 1
    if (i < n) for (j in (i + 1):n) {
      if (is.na(A[i, j]) && !is.na(A[j, i])) A[i, j] <- 1 / A[j, i]
      A[j, i] <- 1 / A[i, j]
    }
  }
  A
}

#' Validate a pairwise comparison matrix
#'
#' @param A Matrix after [ahp_complete()].
#' @param strict_scale If TRUE, every judgement must be on the Saaty scale.
#' @param label Name used in messages.
#' @return Character vector of problems (empty if valid).
#' @export
ahp_validate <- function(A, strict_scale = TRUE, label = "Matrix") {
  errs <- character()
  if (nrow(A) != ncol(A)) return(sprintf("%s is not square.", label))
  if (nrow(A) < 2) return(sprintf("%s needs at least 2 items.", label))
  up <- A[upper.tri(A)]
  if (any(is.na(up))) {
    w <- which(is.na(A) & upper.tri(A), arr.ind = TRUE)
    errs <- c(errs, sprintf("%s: missing judgement in row %d, column %d.", label, w[, 1], w[, 2]))
  }
  if (any(up <= 0, na.rm = TRUE)) errs <- c(errs, sprintf("%s: judgements must be positive.", label))
  if (strict_scale) {
    ok <- vapply(up, function(v) is.na(v) || any(abs(v - saaty_values()) < 1e-6), logical(1))
    if (any(!ok)) {
      errs <- c(errs, sprintf("%s: value %s is not on the Saaty 1-9 scale (use 1-9 or 1/2-1/9).",
                              label, format_judgement(up[!ok])))
    }
  }
  utils::head(errs, 20)
}

#' Priority weights and consistency of a pairwise comparison matrix
#'
#' @param A A complete reciprocal matrix.
#' @param method "eigen" (principal right eigenvector) or "geometric"
#'   (normalised row geometric means).
#' @return A list with weights, lambda_max, CI, RI and CR.
#' @export
ahp_weights <- function(A, method = c("eigen", "geometric")) {
  method <- match.arg(method)
  A <- as.matrix(A)
  n <- nrow(A)
  if (n == 1) {
    w <- stats::setNames(1, rownames(A))
    return(list(weights = w, lambda_max = 1, CI = 0, RI = 0, CR = 0, n = 1, method = method))
  }
  if (method == "eigen") {
    e <- eigen(A)
    k <- which.max(Re(e$values))
    w <- abs(Re(e$vectors[, k]))
    w <- w / sum(w)
    lambda <- Re(e$values[k])
  } else {
    w <- apply(A, 1, geo_mean)
    w <- w / sum(w)
    lambda <- mean((A %*% w) / w)
  }
  names(w) <- rownames(A) %||% paste0("C", seq_len(n))
  CI <- if (n > 2) (lambda - n) / (n - 1) else 0
  RI <- ahp_ri(n)
  CR <- if (n > 2 && RI > 0) CI / RI else 0
  list(weights = w, lambda_max = lambda, CI = max(CI, 0), RI = RI, CR = max(CR, 0),
       n = n, method = method)
}

#' Aggregate several experts' pairwise matrices
#'
#' @param mats List of complete reciprocal matrices (same size).
#' @param expert_weights Optional numeric weights, one per expert.
#' @return The element-wise weighted geometric mean matrix (AIJ).
#' @export
ahp_aggregate <- function(mats, expert_weights = NULL) {
  if (length(mats) == 1) return(mats[[1]])
  n <- nrow(mats[[1]])
  if (any(vapply(mats, nrow, 1L) != n)) stop("All expert matrices must be the same size.")
  w <- expert_weights %||% rep(1, length(mats))
  out <- mats[[1]]
  for (i in seq_len(n)) for (j in seq_len(n)) {
    out[i, j] <- geo_mean(vapply(mats, function(m) m[i, j], 1), w)
  }
  out
}

#' Aggregation of individual priorities (AIP)
#'
#' @return Normalised weighted geometric mean of each expert's weights.
#' @param mats List of complete reciprocal matrices.
#' @param method Weighting method, see [ahp_weights()].
#' @param expert_weights Optional expert weights.
#' @export
ahp_aip <- function(mats, method = "eigen", expert_weights = NULL) {
  W <- vapply(mats, function(m) ahp_weights(m, method)$weights, numeric(nrow(mats[[1]])))
  W <- matrix(W, nrow = nrow(mats[[1]]))
  ew <- expert_weights %||% rep(1, length(mats))
  w <- apply(W, 1, geo_mean, w = ew)
  stats::setNames(w / sum(w), rownames(mats[[1]]))
}

#' Find the judgement that contributes most to inconsistency
#'
#' Uses Saaty's ratio e_ij = a_ij * w_j / w_i; the cell with the largest
#' max(e, 1/e) is the most inconsistent. The suggested value is the Saaty
#' scale value closest to w_i / w_j.
#'
#' @return A one-row data frame (row, col, current, suggested, deviation).
#' @param A Complete reciprocal matrix.
#' @param weights Priority weights of `A`.
#' @export
ahp_inconsistency_hint <- function(A, weights) {
  n <- nrow(A)
  best <- NULL
  for (i in seq_len(n - 1)) for (j in (i + 1):n) {
    e <- A[i, j] * weights[j] / weights[i]
    dev <- max(e, 1 / e)
    if (is.null(best) || dev > best$deviation) {
      ideal <- weights[i] / weights[j]
      sv <- saaty_values()
      sug <- sv[which.min(abs(log(sv) - log(ideal)))]
      best <- data.frame(row = rownames(A)[i] %||% i, col = colnames(A)[j] %||% j,
                         current = format_judgement(A[i, j]),
                         suggested = format_judgement(sug),
                         deviation = dev, stringsAsFactors = FALSE)
    }
  }
  best
}

#' Run a full AHP analysis (criteria and optional alternatives)
#'
#' @param criteria List of expert criteria matrices (complete or upper triangle).
#' @param alternatives Optional named list, one element per leaf of the
#'   hierarchy (each sub-criterion, and each criterion that has no
#'   sub-criteria), each a list of expert matrices comparing the alternatives.
#' @param subcriteria Optional named list, one element per criterion that has
#'   sub-criteria, each a list of expert matrices comparing them.
#' @param aggregation "AIJ" or "AIP".
#' @param method Weighting method passed to [ahp_weights()].
#' @param expert_weights Optional expert weights.
#' @return A list with criteria weights, per-expert consistency, local
#'   alternative weights and global scores.
#' @export
ahp_run <- function(criteria, alternatives = NULL, aggregation = c("AIJ", "AIP"),
                    method = c("eigen", "geometric"), expert_weights = NULL,
                    subcriteria = NULL) {
  aggregation <- match.arg(aggregation)
  method <- match.arg(method)
  crit <- lapply(criteria, ahp_complete)
  errs <- unlist(Map(function(m, k) ahp_validate(m, label = paste("Criteria matrix,", k)),
                     crit, names(crit) %||% paste0("E", seq_along(crit))))
  if (length(errs)) stop(paste(errs, collapse = "\n"), call. = FALSE)

  ex_names <- names(crit) %||% paste0("E", seq_along(crit))
  per_expert <- do.call(rbind, Map(function(m, k) {
    r <- ahp_weights(m, method)
    data.frame(expert = k, lambda_max = r$lambda_max, CI = r$CI, CR = r$CR,
               stringsAsFactors = FALSE)
  }, crit, ex_names))

  agg_mat <- ahp_aggregate(crit, expert_weights)
  agg <- ahp_weights(agg_mat, method)
  cw <- if (aggregation == "AIJ") agg$weights else ahp_aip(crit, method, expert_weights)

  res <- list(criteria_matrix = agg_mat, criteria = agg, criteria_weights = cw,
              per_expert = per_expert, aggregation = aggregation, method = method,
              hint = if (agg$CR > 0.1) ahp_inconsistency_hint(agg_mat, agg$weights) else NULL)

  level <- function(mats, label) {
    ms <- lapply(mats, ahp_complete)
    e2 <- unlist(lapply(seq_along(ms), function(k) ahp_validate(ms[[k]],
                   label = sprintf("%s, expert %s", label, names(ms)[k] %||% k))))
    if (length(e2)) stop(paste(e2, collapse = "\n"), call. = FALSE)
    am <- ahp_aggregate(ms, expert_weights)
    aw <- ahp_weights(am, method)
    list(weights = if (aggregation == "AIJ") aw$weights else ahp_aip(ms, method, expert_weights),
         matrix = am, lambda_max = aw$lambda_max, CI = aw$CI, CR = aw$CR)
  }
  hierarchy_run(res, cw, subcriteria, alternatives, level)
}

#' Combine criteria, sub-criteria and alternatives into global results
#'
#' Shared by [ahp_run()] and [fahp_run()].
#'
#' @param res Result list built so far.
#' @param cw Named criteria weights.
#' @param subcriteria Named list (by criterion id) of expert matrices
#'   comparing that criterion's sub-criteria; criteria without an entry have
#'   no sub-criteria.
#' @param alternatives Named list (by leaf id: a sub-criterion, or a
#'   criterion without sub-criteria) of expert matrices comparing the
#'   alternatives under that leaf.
#' @param level Function(mats, label) returning weights, matrix and
#'   consistency for one set of expert matrices.
#' @keywords internal
hierarchy_run <- function(res, cw, subcriteria, alternatives, level) {
  subcriteria <- subcriteria[vapply(subcriteria, function(x) length(x) > 0, logical(1))]
  leaf_w <- numeric(); leaf_parent <- character()
  sub_rows <- list(); sub_cons <- list(); sub_mats <- list()
  for (cn in names(cw)) {
    if (!is.null(subcriteria[[cn]])) {
      lv <- level(subcriteria[[cn]], sprintf("Sub-criteria of %s", cn))
      sub_mats[[cn]] <- lv$matrix
      sub_rows[[cn]] <- data.frame(criterion = cn, subcriterion = names(lv$weights),
                                   local_weight = as.vector(lv$weights),
                                   global_weight = as.vector(lv$weights) * cw[[cn]],
                                   stringsAsFactors = FALSE)
      sub_cons[[cn]] <- data.frame(criterion = cn, lambda_max = lv$lambda_max,
                                   CI = lv$CI, CR = lv$CR, stringsAsFactors = FALSE)
      leaf_w <- c(leaf_w, stats::setNames(as.vector(lv$weights) * cw[[cn]], names(lv$weights)))
      leaf_parent <- c(leaf_parent, stats::setNames(rep(cn, length(lv$weights)), names(lv$weights)))
    } else {
      leaf_w <- c(leaf_w, cw[cn])
      leaf_parent <- c(leaf_parent, stats::setNames(cn, cn))
    }
  }
  if (any(duplicated(names(leaf_w)))) stop("Criterion and sub-criterion ids must all be different.", call. = FALSE)
  res$leaf_weights <- leaf_w
  res$leaf_parent <- leaf_parent
  if (length(sub_rows)) {
    res$subcriteria <- do.call(rbind, sub_rows)
    rownames(res$subcriteria) <- NULL
    res$sub_consistency <- do.call(rbind, sub_cons)
    res$sub_matrices <- sub_mats
  }

  if (!is.null(alternatives) && length(alternatives)) {
    local <- list(); alt_cons <- list(); alt_mats <- list()
    for (lf in names(leaf_w)) {
      if (is.null(alternatives[[lf]])) stop(sprintf("No alternatives matrices for %s.", lf), call. = FALSE)
      lv <- level(alternatives[[lf]], sprintf("Alternatives under %s", lf))
      local[[lf]] <- lv$weights
      alt_mats[[lf]] <- lv$matrix
      alt_cons[[lf]] <- data.frame(criterion = lf, lambda_max = lv$lambda_max,
                                   CI = lv$CI, CR = lv$CR, stringsAsFactors = FALSE)
    }
    LL <- do.call(cbind, local)
    colnames(LL) <- names(leaf_w)
    global <- as.vector(LL %*% leaf_w)
    names(global) <- rownames(LL)
    # alternatives' scores under each top-level criterion (for sensitivity)
    L <- vapply(names(cw), function(cn) {
      lf <- names(leaf_parent)[leaf_parent == cn]
      as.vector(LL[, lf, drop = FALSE] %*% (leaf_w[lf] / sum(leaf_w[lf])))
    }, numeric(nrow(LL)))
    L <- matrix(L, nrow(LL), dimnames = list(rownames(LL), names(cw)))
    res$alt_local <- L
    res$alt_local_leaf <- LL
    res$alt_matrices <- alt_mats
    res$alt_consistency <- do.call(rbind, alt_cons)
    rownames(res$alt_consistency) <- NULL
    res$global <- global
    res$ranking <- data.frame(alternative = names(global), score = global,
                              rank = rank(-global, ties.method = "min"),
                              stringsAsFactors = FALSE, row.names = NULL)
    res$ranking <- res$ranking[order(res$ranking$rank), ]
  }
  res
}

#' One-way sensitivity of the alternative ranking to each criterion weight
#'
#' The weight of one criterion is varied from 0 to 1 and the others are
#' rescaled in proportion to their original weights.
#'
#' @param cw Named criteria weights.
#' @param local Alternatives x criteria matrix of local weights.
#' @return Long data frame: criterion, weight, alternative, score.
#' @param steps Weights to test for each criterion.
#' @export
ahp_sensitivity <- function(cw, local, steps = seq(0, 1, by = 0.05)) {
  out <- list()
  for (k in names(cw)) {
    rest <- cw[names(cw) != k]
    for (s in steps) {
      w <- cw
      w[k] <- s
      w[names(rest)] <- if (sum(rest) > 0) rest / sum(rest) * (1 - s) else (1 - s) / length(rest)
      sc <- as.vector(local[, names(w)] %*% w)
      out[[length(out) + 1]] <- data.frame(criterion = k, weight = s,
                                           alternative = rownames(local), score = sc,
                                           stringsAsFactors = FALSE)
    }
  }
  do.call(rbind, out)
}
