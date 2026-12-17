# Fuzzy Delphi Method ---------------------------------------------------------

#' Built-in linguistic scales for the Fuzzy Delphi Method
#'
#' @param points 5 or 7.
#' @return A data frame with columns code, label, l, m, u.
#' @export
fdelphi_scale <- function(points = c("5", "7")) {
  points <- as.character(points)
  points <- match.arg(points)
  if (points == "5") {
    data.frame(
      code  = 1:5,
      label = c("Very low", "Low", "Medium", "High", "Very high"),
      l     = c(0, 0, 0.25, 0.5, 0.75),
      m     = c(0, 0.25, 0.5, 0.75, 1),
      u     = c(0.25, 0.5, 0.75, 1, 1),
      stringsAsFactors = FALSE
    )
  } else {
    data.frame(
      code  = 1:7,
      label = c("Extremely low", "Very low", "Low", "Medium",
                "High", "Very high", "Extremely high"),
      l     = c(0, 0, 0.1, 0.3, 0.5, 0.7, 0.9),
      m     = c(0, 0.1, 0.3, 0.5, 0.7, 0.9, 1),
      u     = c(0.1, 0.3, 0.5, 0.7, 0.9, 1, 1),
      stringsAsFactors = FALSE
    )
  }
}

#' Check that a linguistic scale is valid
#' @keywords internal
validate_scale <- function(scale) {
  errs <- character()
  need <- c("code", "label", "l", "m", "u")
  miss <- setdiff(need, names(scale))
  if (length(miss)) return(paste("Scale is missing column(s):", paste(miss, collapse = ", ")))
  if (any(duplicated(scale$code))) errs <- c(errs, "Scale codes must be unique.")
  if (any(duplicated(tolower(scale$label)))) errs <- c(errs, "Scale labels must be unique.")
  bad <- which(!(scale$l <= scale$m & scale$m <= scale$u))
  if (length(bad)) errs <- c(errs, paste0("Scale rows must satisfy l <= m <= u (check row ",
                                          paste(bad, collapse = ", "), ")."))
  errs
}

#' Convert ratings (codes or labels) to scale row indices
#'
#' @param ratings Data frame or matrix: one row per expert, one column per factor.
#' @param scale A scale data frame (see [fdelphi_scale()]).
#' @return An integer matrix of row indices into `scale`, same shape as `ratings`.
#' @keywords internal
fdelphi_index <- function(ratings, scale) {
  r <- as.matrix(ratings)
  idx <- matrix(NA_integer_, nrow(r), ncol(r), dimnames = dimnames(r))
  codes <- as.character(scale$code)
  labels <- tolower(trimws(scale$label))
  for (i in seq_len(nrow(r))) {
    for (j in seq_len(ncol(r))) {
      v <- trimws(as.character(r[i, j]))
      if (is.na(v) || v == "") next
      # numeric codes may arrive as "3" or "3.0"
      num <- suppressWarnings(as.numeric(v))
      k <- if (!is.na(num)) match(as.character(num), codes) else match(tolower(v), labels)
      idx[i, j] <- k
    }
  }
  idx
}

#' Validate Fuzzy Delphi ratings
#'
#' @return A character vector of problems (empty when the input is valid).
#' @param ratings Data frame: one row per expert, one column per factor.
#' @param scale Linguistic scale, see [fdelphi_scale()].
#' @export
fdelphi_validate <- function(ratings, scale) {
  errs <- validate_scale(scale)
  if (length(errs)) return(errs)
  r <- as.matrix(ratings)
  if (nrow(r) < 2) errs <- c(errs, "At least 2 experts are needed.")
  if (ncol(r) < 1) errs <- c(errs, "At least 1 factor is needed.")
  idx <- fdelphi_index(r, scale)
  blank <- is.na(r) | trimws(as.character(r)) == ""
  if (any(blank)) {
    w <- which(blank, arr.ind = TRUE)
    errs <- c(errs, sprintf("Missing rating: expert %s, factor %s.",
                            rownames(r)[w[, 1]] %||% w[, 1],
                            colnames(r)[w[, 2]] %||% w[, 2]))
  }
  bad <- is.na(idx) & !blank
  if (any(bad)) {
    w <- which(bad, arr.ind = TRUE)
    errs <- c(errs, sprintf("Value '%s' (expert %s, factor %s) is not on the scale.",
                            trimws(r[bad]), rownames(r)[w[, 1]] %||% w[, 1],
                            colnames(r)[w[, 2]] %||% w[, 2]))
  }
  utils::head(errs, 20)
}

#' Run the Fuzzy Delphi Method
#'
#' Each rating is converted to a triangular fuzzy number. Ratings are
#' aggregated per factor, defuzzified by centre of area and compared with a
#' threshold. Expert consensus is measured with the vertex distance between
#' each expert's TFN and the factor's average TFN (Cheng and Lin, 2002).
#'
#' @param ratings Data frame: one row per expert, one column per factor.
#'   Values are scale codes or labels.
#' @param scale Linguistic scale, see [fdelphi_scale()].
#' @param aggregation "minmax_geo" (l = min, m = geometric mean, u = max),
#'   "minmax_mean" (l = min, m = arithmetic mean, u = max) or
#'   "average" (arithmetic mean of l, m and u).
#' @param threshold Acceptance threshold for the defuzzified score.
#' @param d_threshold Expert distance at or below which an expert agrees.
#' @param pct_threshold Share of experts that must agree for consensus.
#' @param require_consensus If TRUE, a factor is accepted only when it also
#'   reaches consensus.
#' @return A list with `table` (one row per factor), `distances`
#'   (expert x factor matrix) and `settings`.
#' @export
fdelphi_run <- function(ratings, scale = fdelphi_scale("5"),
                        aggregation = c("minmax_geo", "minmax_mean", "average"),
                        threshold = 0.7, d_threshold = 0.2, pct_threshold = 0.75,
                        require_consensus = FALSE) {
  aggregation <- match.arg(aggregation)
  errs <- fdelphi_validate(ratings, scale)
  if (length(errs)) stop(paste(errs, collapse = "\n"), call. = FALSE)

  r <- as.matrix(ratings)
  if (is.null(colnames(r))) colnames(r) <- paste0("F", seq_len(ncol(r)))
  if (is.null(rownames(r))) rownames(r) <- paste0("E", seq_len(nrow(r)))
  idx <- fdelphi_index(r, scale)
  L <- matrix(scale$l[idx], nrow(r), dimnames = dimnames(r))
  M <- matrix(scale$m[idx], nrow(r), dimnames = dimnames(r))
  U <- matrix(scale$u[idx], nrow(r), dimnames = dimnames(r))

  agg <- switch(aggregation,
    minmax_geo  = list(l = apply(L, 2, min), m = apply(M, 2, geo_mean), u = apply(U, 2, max)),
    minmax_mean = list(l = apply(L, 2, min), m = colMeans(M), u = apply(U, 2, max)),
    average     = list(l = colMeans(L), m = colMeans(M), u = colMeans(U))
  )
  crisp <- defuzz_coa(agg$l, agg$m, agg$u)

  # consensus: distance of each expert from the average TFN
  avg <- list(l = colMeans(L), m = colMeans(M), u = colMeans(U))
  D <- sqrt(((L - rep(avg$l, each = nrow(r)))^2 +
             (M - rep(avg$m, each = nrow(r)))^2 +
             (U - rep(avg$u, each = nrow(r)))^2) / 3)
  pct <- colMeans(D <= d_threshold + 1e-12)
  consensus <- pct >= pct_threshold

  accepted <- crisp >= threshold - 1e-12
  if (require_consensus) accepted <- accepted & consensus

  table <- data.frame(
    factor = colnames(r),
    l = agg$l, m = agg$m, u = agg$u,
    score = crisp,
    mean_distance = colMeans(D),
    pct_agree = pct,
    consensus = consensus,
    decision = ifelse(accepted, "Accept", "Reject"),
    stringsAsFactors = FALSE, row.names = NULL
  )
  list(
    table = table,
    distances = D,
    settings = list(aggregation = aggregation, threshold = threshold,
                    d_threshold = d_threshold, pct_threshold = pct_threshold,
                    require_consensus = require_consensus,
                    n_experts = nrow(r), n_factors = ncol(r))
  )
}

#' Which factors change decision across a range of thresholds
#'
#' @param result Output of [fdelphi_run()].
#' @param thresholds Thresholds to test.
#' @return Long data frame: threshold, factor, decision.
#' @export
fdelphi_sensitivity <- function(result, thresholds = seq(0.5, 0.8, by = 0.05)) {
  tb <- result$table
  req <- isTRUE(result$settings$require_consensus)
  out <- lapply(thresholds, function(t) {
    acc <- tb$score >= t - 1e-12
    if (req) acc <- acc & tb$consensus
    data.frame(threshold = t, factor = tb$factor,
               decision = ifelse(acc, "Accept", "Reject"), stringsAsFactors = FALSE)
  })
  do.call(rbind, out)
}

# Multiple rounds --------------------------------------------------------------

#' Store one Fuzzy Delphi round
#'
#' @param ratings Ratings used in the round (experts x factors).
#' @param result Output of [fdelphi_run()] on those ratings.
#' @param scale Scale used in the round.
#' @param label Round label, such as "Round 1".
#' @param factors Optional data frame with columns id and name.
#' @return A list with label, ratings, scale, result and factors.
#' @export
fdelphi_round <- function(ratings, result, scale, label, factors = NULL) {
  if (is.null(factors)) factors <- data.frame(id = colnames(ratings), name = "", stringsAsFactors = FALSE)
  list(label = label, ratings = as.data.frame(ratings, stringsAsFactors = FALSE, check.names = FALSE),
       scale = scale, result = result, factors = factors)
}

#' Compare Fuzzy Delphi rounds and check stability
#'
#' Factors are compared between each round and the round before it. A factor
#' is stable in a round when its defuzzified score moved by at most
#' `score_tol` and, among the experts who rated it in both rounds, the share
#' who changed their rating is at most `change_tol`. The first round of a
#' factor has no stability verdict.
#'
#' @param rounds List of rounds made with [fdelphi_round()], oldest first.
#' @param score_tol Largest score change that still counts as stable.
#' @param change_tol Largest share of experts changing their rating that
#'   still counts as stable (15 percent is a common rule).
#' @return A list with
#'   `summary` (one row per round),
#'   `scores` and `decisions` (factor x round, NA where a factor was not rated),
#'   `changes` (one row per factor and round from round 2: score change,
#'   share of experts changing, stable),
#'   `latest` (the last round's row for each factor rated in it) and
#'   `stable_all` (TRUE when every factor in the last round is stable).
#' @export
fdelphi_rounds_compare <- function(rounds, score_tol = 0.1, change_tol = 0.15) {
  if (!length(rounds)) stop("No rounds to compare.", call. = FALSE)
  labs <- vapply(rounds, `[[`, "", "label")
  if (any(duplicated(labs))) stop("Round labels must all be different.", call. = FALSE)
  ids <- unique(unlist(lapply(rounds, function(r) r$result$table$factor)))
  scores <- matrix(NA_real_, length(ids), length(rounds), dimnames = list(ids, labs))
  decisions <- matrix(NA_character_, length(ids), length(rounds), dimnames = list(ids, labs))
  for (k in seq_along(rounds)) {
    tb <- rounds[[k]]$result$table
    scores[tb$factor, k] <- tb$score
    decisions[tb$factor, k] <- tb$decision
  }
  summary <- data.frame(
    round = labs,
    experts = vapply(rounds, function(r) r$result$settings$n_experts, 0),
    factors = vapply(rounds, function(r) r$result$settings$n_factors, 0),
    accepted = vapply(rounds, function(r) sum(r$result$table$decision == "Accept"), 0),
    consensus = vapply(rounds, function(r) sum(r$result$table$consensus), 0),
    threshold = vapply(rounds, function(r) r$result$settings$threshold, 0),
    stringsAsFactors = FALSE)

  changes <- list()
  for (k in seq_along(rounds)[-1]) {
    a <- rounds[[k - 1]]; b <- rounds[[k]]
    ia <- fdelphi_index(a$ratings, a$scale); ib <- fdelphi_index(b$ratings, b$scale)
    for (f in b$result$table$factor) {
      if (is.na(scores[f, k - 1])) next
      ex <- intersect(rownames(ia), rownames(ib))
      ex <- ex[!is.na(ia[ex, f]) & !is.na(ib[ex, f])]
      # compare TFNs, so a changed scale still compares like for like
      tfn <- function(sc, i) cbind(sc$l[i], sc$m[i], sc$u[i])
      share <- if (length(ex)) {
        mean(rowSums(abs(tfn(a$scale, ia[ex, f]) - tfn(b$scale, ib[ex, f]))) > 1e-9)
      } else NA_real_
      d <- scores[f, k] - scores[f, k - 1]
      changes[[length(changes) + 1]] <- data.frame(
        factor = f, round = labs[k], score_change = d, experts_compared = length(ex),
        pct_changed = share,
        stable = abs(d) <= score_tol + 1e-12 && (is.na(share) || share <= change_tol + 1e-12),
        decision_changed = decisions[f, k] != decisions[f, k - 1],
        stringsAsFactors = FALSE)
    }
  }
  changes <- if (length(changes)) do.call(rbind, changes) else
    data.frame(factor = character(), round = character(), score_change = numeric(),
               experts_compared = integer(), pct_changed = numeric(), stable = logical(),
               decision_changed = logical(), stringsAsFactors = FALSE)

  last <- rounds[[length(rounds)]]
  lt <- last$result$table[, c("factor", "score", "consensus", "decision")]
  ch <- changes[changes$round == labs[length(labs)], , drop = FALSE]
  lt$rounds_rated <- rowSums(!is.na(scores[lt$factor, , drop = FALSE]))
  lt$score_change <- ch$score_change[match(lt$factor, ch$factor)]
  lt$pct_changed <- ch$pct_changed[match(lt$factor, ch$factor)]
  lt$stable <- ch$stable[match(lt$factor, ch$factor)]
  rownames(lt) <- NULL
  list(summary = summary, scores = scores, decisions = decisions, changes = changes,
       latest = lt, stable_all = length(rounds) > 1 && all(lt$stable %in% TRUE),
       settings = list(score_tol = score_tol, change_tol = change_tol))
}

#' Factors to carry into the next Fuzzy Delphi round
#'
#' @param result Output of [fdelphi_run()] for the current round.
#' @param which "all" (every factor), "accepted", "no_consensus" (factors
#'   whose experts have not yet agreed) or "not_stable" (needs `compare`).
#' @param compare Output of [fdelphi_rounds_compare()], for "not_stable".
#' @return Character vector of factor ids.
#' @export
fdelphi_next_factors <- function(result, which = c("all", "accepted", "no_consensus", "not_stable"),
                                 compare = NULL) {
  which <- match.arg(which)
  tb <- result$table
  switch(which,
    all = tb$factor,
    accepted = tb$factor[tb$decision == "Accept"],
    no_consensus = tb$factor[!tb$consensus],
    not_stable = {
      if (is.null(compare)) tb$factor
      else compare$latest$factor[!(compare$latest$stable %in% TRUE)]
    })
}

`%||%` <- function(a, b) if (is.null(a)) b else a
