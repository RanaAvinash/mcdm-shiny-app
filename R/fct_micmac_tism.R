# MICMAC ------------------------------------------------------------------------

#' MICMAC classification of factors
#'
#' Driving power is the row sum and dependence power the column sum of the
#' final reachability matrix. Both axes are split at n / 2.
#'
#' @param frm Final reachability matrix.
#' @param tie How to treat a value exactly on the cut line: "low" or "high".
#' @return Data frame: factor, driving, dependence, cluster, on_boundary.
#' @export
micmac_run <- function(frm, tie = c("low", "high")) {
  tie <- match.arg(tie)
  n <- nrow(frm)
  cut <- n / 2
  drv <- rowSums(frm); dep <- colSums(frm)
  hi <- function(x) if (tie == "high") x >= cut else x > cut
  cluster <- ifelse(!hi(drv) & !hi(dep), "I. Autonomous",
             ifelse(!hi(drv) &  hi(dep), "II. Dependent",
             ifelse( hi(drv) &  hi(dep), "III. Linkage", "IV. Independent (driving)")))
  data.frame(factor = rownames(frm) %||% paste0("F", 1:n), driving = drv, dependence = dep,
             cluster = cluster, on_boundary = (drv == cut | dep == cut),
             stringsAsFactors = FALSE, row.names = NULL)
}

# TISM --------------------------------------------------------------------------

#' Blank interpretation table for TISM
#'
#' One row per link in the initial reachability matrix (direct links) and
#' one per transitive link of the final reachability matrix.
#'
#' @param ism Output of [ism_run()].
#' @return Data frame: from, to, link_type, keep, interpretation.
#' @export
tism_links <- function(ism) {
  ids <- rownames(ism$frm)
  n <- length(ids)
  rows <- list()
  for (i in seq_len(n)) for (j in seq_len(n)) {
    if (i == j) next
    if (ism$irm[i, j] > 0) {
      rows[[length(rows) + 1]] <- data.frame(from = ids[i], to = ids[j], link_type = "Direct",
                                             keep = TRUE, interpretation = "", stringsAsFactors = FALSE)
    } else if (ism$transitive[i, j]) {
      rows[[length(rows) + 1]] <- data.frame(from = ids[i], to = ids[j], link_type = "Transitive",
                                             keep = FALSE, interpretation = "", stringsAsFactors = FALSE)
    }
  }
  if (!length(rows)) return(data.frame(from = character(), to = character(), link_type = character(),
                                       keep = logical(), interpretation = character()))
  do.call(rbind, rows)
}

#' Merge user interpretations into the TISM link table
#'
#' @param links Output of [tism_links()].
#' @param interp Data frame with columns from, to and interpretation, and
#'   optionally keep (TRUE/FALSE or Y/N).
#' @export
tism_merge <- function(links, interp) {
  if (is.null(interp) || !nrow(interp)) return(links)
  names(interp) <- tolower(names(interp))
  key_l <- paste(links$from, links$to)
  key_i <- paste(trimws(interp$from), trimws(interp$to))
  m <- match(key_l, key_i)
  has <- !is.na(m)
  if ("interpretation" %in% names(interp))
    links$interpretation[has] <- as.character(interp$interpretation[m[has]])
  if ("keep" %in% names(interp)) {
    k <- toupper(trimws(as.character(interp$keep[m[has]])))
    links$keep[has] <- k %in% c("TRUE", "Y", "YES", "1")
  }
  links$interpretation[is.na(links$interpretation)] <- ""
  links
}

#' Run TISM on top of an ISM result
#'
#' @param ism Output of [ism_run()].
#' @param links Link table from [tism_links()] (edited by the user).
#' @return A list with the edges to draw, the interpretive matrix and
#'   validation messages.
#' @export
tism_run <- function(ism, links) {
  ids <- rownames(ism$frm)
  edges <- ism$edges
  edges$interpretation <- ""
  key <- paste(links$from, links$to)
  for (r in seq_len(nrow(edges))) {
    k <- match(paste(edges$from[r], edges$to[r]), key)
    if (!is.na(k)) edges$interpretation[r] <- links$interpretation[k]
  }
  sig <- links[links$link_type == "Transitive" & links$keep, , drop = FALSE]
  if (nrow(sig)) {
    edges <- rbind(edges, data.frame(from = sig$from, to = sig$to, type = "transitive",
                                     interpretation = sig$interpretation, stringsAsFactors = FALSE))
  }
  edges$no <- seq_len(nrow(edges))
  im <- matrix("", length(ids), length(ids), dimnames = list(ids, ids))
  kept <- links[links$keep, , drop = FALSE]
  for (r in seq_len(nrow(kept))) {
    im[kept$from[r], kept$to[r]] <- if (nzchar(kept$interpretation[r])) kept$interpretation[r] else "1"
  }
  diag(im) <- "-"
  missing <- kept[!nzchar(trimws(kept$interpretation)), c("from", "to")]
  msgs <- if (nrow(missing)) sprintf("No interpretation for kept link %s -> %s.", missing$from, missing$to) else character()
  bad <- links$keep & !(ism$frm[cbind(links$from, links$to)] > 0)
  if (any(bad)) msgs <- c(msgs, sprintf("Link %s -> %s is not in the final reachability matrix.",
                                       links$from[bad], links$to[bad]))
  list(edges = edges, interpretive_matrix = im, messages = msgs)
}
