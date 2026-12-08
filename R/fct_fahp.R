# Fuzzy AHP -------------------------------------------------------------------

#' Default triangular fuzzy scale for Fuzzy AHP
#'
#' Maps Saaty values 1-9 to TFNs. Reciprocal judgements (1/k) use the
#' reciprocal TFN (1/u, 1/m, 1/l).
#' @export
fahp_scale <- function() {
  data.frame(
    saaty = 1:9,
    label = c("Equal", "Equal to moderate", "Moderate", "Moderate to strong", "Strong",
              "Strong to very strong", "Very strong", "Very to extremely strong", "Extreme"),
    l = c(1, 1, 2, 3, 4, 5, 6, 7, 9),
    m = c(1, 2, 3, 4, 5, 6, 7, 8, 9),
    u = c(1, 3, 4, 5, 6, 7, 8, 9, 9),
    stringsAsFactors = FALSE
  )
}

#' Convert a crisp Saaty matrix to a fuzzy (TFN) matrix
#'
#' @param A Complete reciprocal matrix on the Saaty scale.
#' @param scale Fuzzy scale, see [fahp_scale()].
#' @return list(l, m, u) of matrices.
#' @export
fahp_fuzzify <- function(A, scale = fahp_scale()) {
  n <- nrow(A)
  L <- M <- U <- matrix(1, n, n, dimnames = dimnames(A))
  for (i in seq_len(n)) for (j in seq_len(n)) {
    if (i == j) next
    a <- A[i, j]
    if (a >= 1 - 1e-9) {
      k <- match(round(a), scale$saaty)
      if (is.na(k) || abs(a - round(a)) > 1e-6) stop(sprintf("Value %s is not on the fuzzy scale.", format_judgement(a)))
      L[i, j] <- scale$l[k]; M[i, j] <- scale$m[k]; U[i, j] <- scale$u[k]
    } else {
      inv <- 1 / a
      k <- match(round(inv), scale$saaty)
      if (is.na(k) || abs(inv - round(inv)) > 1e-6) stop(sprintf("Value %s is not on the fuzzy scale.", format_judgement(a)))
      L[i, j] <- 1 / scale$u[k]; M[i, j] <- 1 / scale$m[k]; U[i, j] <- 1 / scale$l[k]
    }
  }
  list(l = L, m = M, u = U)
}

#' Aggregate fuzzy matrices from several experts by fuzzy geometric mean
#' @param fmats List of fuzzy matrices, each list(l, m, u).
#' @param expert_weights Optional expert weights.
#' @export
fahp_aggregate <- function(fmats, expert_weights = NULL) {
  if (length(fmats) == 1) return(fmats[[1]])
  w <- expert_weights %||% rep(1, length(fmats))
  agg <- function(part) {
    out <- fmats[[1]][[part]]
    for (i in seq_len(nrow(out))) for (j in seq_len(ncol(out))) {
      out[i, j] <- geo_mean(vapply(fmats, function(f) f[[part]][i, j], 1), w)
    }
    out
  }
  list(l = agg("l"), m = agg("m"), u = agg("u"))
}

#' Fuzzy weights by Buckley's geometric mean method
#'
#' r_i = (prod_j a_ij)^(1/n) for each of l, m, u; w_i = r_i x (sum r)^-1,
#' i.e. (l_i / sum u, m_i / sum m, u_i / sum l). Crisp weights are the
#' centre of area of w_i, normalised to sum to 1.
#'
#' @param F list(l, m, u) of matrices.
#' @return A data frame with fuzzy weights, crisp and normalised weights.
#' @export
fahp_buckley <- function(F) {
  n <- nrow(F$m)
  rl <- apply(F$l, 1, geo_mean); rm <- apply(F$m, 1, geo_mean); ru <- apply(F$u, 1, geo_mean)
  wl <- rl / sum(ru); wm <- rm / sum(rm); wu <- ru / sum(rl)
  crisp <- defuzz_coa(wl, wm, wu)
  data.frame(item = rownames(F$m) %||% paste0("C", seq_len(n)),
             l = wl, m = wm, u = wu, crisp = crisp, weight = crisp / sum(crisp),
             stringsAsFactors = FALSE, row.names = NULL)
}

#' Degree of possibility V(M2 >= M1) for TFNs
#' @keywords internal
possibility <- function(M2, M1) {
  if (M2[2] >= M1[2]) return(1)
  if (M1[1] >= M2[3]) return(0)
  (M1[1] - M2[3]) / ((M2[2] - M2[3]) - (M1[2] - M1[1]))
}

#' Fuzzy weights by Chang's extent analysis
#'
#' S_i = sum_j M_ij x (sum_i sum_j M_ij)^-1; d(A_i) = min_k V(S_i >= S_k);
#' weights are d normalised to sum to 1.
#'
#' @param F list(l, m, u) of matrices.
#' @return A data frame with synthetic extents, d and normalised weights.
#' @export
fahp_chang <- function(F) {
  n <- nrow(F$m)
  sl <- rowSums(F$l); sm <- rowSums(F$m); su <- rowSums(F$u)
  Sl <- sl / sum(su); Sm <- sm / sum(sm); Su <- su / sum(sl)
  d <- vapply(seq_len(n), function(i) {
    min(vapply(setdiff(seq_len(n), i), function(k)
      possibility(c(Sl[i], Sm[i], Su[i]), c(Sl[k], Sm[k], Su[k])), 1))
  }, 1)
  w <- if (sum(d) > 0) d / sum(d) else rep(1 / n, n)
  data.frame(item = rownames(F$m) %||% paste0("C", seq_len(n)),
             l = Sl, m = Sm, u = Su, crisp = d, weight = w,
             stringsAsFactors = FALSE, row.names = NULL)
}

#' Fuzzy weights with the chosen method
#' @param F Fuzzy matrix, list(l, m, u).
#' @param method "buckley" or "chang".
#' @export
fahp_weights <- function(F, method = c("buckley", "chang")) {
  method <- match.arg(method)
  if (method == "buckley") fahp_buckley(F) else fahp_chang(F)
}

#' Run a full Fuzzy AHP analysis
#'
#' Experts give crisp Saaty judgements; each judgement is mapped to a TFN,
#' experts are combined by fuzzy geometric mean and weights are derived with
#' Buckley's or Chang's method. Consistency is checked on the aggregated
#' middle-value (crisp) matrix with Saaty's CR.
#'
#' @inheritParams ahp_run
#' @param method "buckley" or "chang".
#' @param scale Fuzzy scale, see [fahp_scale()].
#' @export
fahp_run <- function(criteria, alternatives = NULL, method = c("buckley", "chang"),
                     scale = fahp_scale(), expert_weights = NULL) {
  method <- match.arg(method)
  crit <- lapply(criteria, ahp_complete)
  errs <- unlist(Map(function(m, k) ahp_validate(m, label = paste("Criteria matrix,", k)),
                     crit, names(crit) %||% paste0("E", seq_along(crit))))
  if (length(errs)) stop(paste(errs, collapse = "\n"), call. = FALSE)
  F <- fahp_aggregate(lapply(crit, fahp_fuzzify, scale = scale), expert_weights)
  w <- fahp_weights(F, method)
  cons <- ahp_weights(F$m, "eigen")
  crisp_ahp <- ahp_weights(ahp_aggregate(crit, expert_weights), "eigen")
  cw <- stats::setNames(w$weight, w$item)
  res <- list(fuzzy_matrix = F, criteria = w, criteria_weights = cw, method = method,
              consistency = data.frame(lambda_max = cons$lambda_max, CI = cons$CI, CR = cons$CR),
              comparison = data.frame(item = w$item, fuzzy_ahp = w$weight,
                                      crisp_ahp = as.vector(crisp_ahp$weights),
                                      stringsAsFactors = FALSE),
              zero_weights = w$item[w$weight < 1e-9])

  if (!is.null(alternatives) && length(alternatives)) {
    local <- list(); cons_alt <- list()
    for (cn in names(cw)) {
      ms <- lapply(alternatives[[cn]], ahp_complete)
      e2 <- unlist(lapply(seq_along(ms), function(k) ahp_validate(ms[[k]],
                     label = sprintf("Alternatives under %s, expert %s", cn, k))))
      if (length(e2)) stop(paste(e2, collapse = "\n"), call. = FALSE)
      Fa <- fahp_aggregate(lapply(ms, fahp_fuzzify, scale = scale), expert_weights)
      wa <- fahp_weights(Fa, method)
      local[[cn]] <- stats::setNames(wa$weight, wa$item)
      ca <- ahp_weights(Fa$m, "eigen")
      cons_alt[[cn]] <- data.frame(criterion = cn, lambda_max = ca$lambda_max, CI = ca$CI, CR = ca$CR)
    }
    L <- do.call(cbind, local)
    colnames(L) <- names(cw)
    global <- as.vector(L %*% cw)
    names(global) <- rownames(L)
    res$alt_local <- L
    res$alt_consistency <- do.call(rbind, cons_alt)
    res$global <- global
    res$ranking <- data.frame(alternative = names(global), score = global,
                              rank = rank(-global, ties.method = "min"),
                              stringsAsFactors = FALSE, row.names = NULL)
    res$ranking <- res$ranking[order(res$ranking$rank), ]
  }
  res
}
