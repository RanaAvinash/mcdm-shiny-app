# Illustrative example data -----------------------------------------------------
#
# These small made-up studies let users try each method with one click.
# They are illustrative only and do not come from a real survey.

#' Example Fuzzy Delphi study (10 candidate factors, 8 experts)
#' @export
example_fdelphi <- function() {
  factors <- data.frame(
    id = paste0("F", 1:10),
    name = c("Lack of top management support", "Lack of financial resources",
             "Lack of skilled workforce", "Inadequate IT infrastructure",
             "Resistance to change", "Lack of government policy",
             "Poor supplier collaboration", "Low customer awareness",
             "Unclear return on investment", "Data security concerns"),
    stringsAsFactors = FALSE)
  ratings <- rbind(
    E1 = c(5, 5, 4, 4, 3, 5, 4, 2, 3, 2),
    E2 = c(5, 4, 4, 5, 4, 4, 3, 2, 3, 3),
    E3 = c(4, 5, 5, 4, 4, 5, 4, 3, 2, 2),
    E4 = c(5, 4, 4, 4, 3, 4, 4, 2, 3, 3),
    E5 = c(4, 5, 4, 3, 4, 5, 3, 3, 2, 2),
    E6 = c(5, 4, 5, 4, 4, 4, 4, 2, 3, 2),
    E7 = c(4, 4, 4, 4, 3, 5, 4, 3, 3, 3),
    E8 = c(5, 5, 4, 4, 4, 4, 3, 2, 2, 2))
  colnames(ratings) <- factors$id
  list(factors = factors,
       experts = data.frame(id = rownames(ratings), name = paste("Expert", 1:8), stringsAsFactors = FALSE),
       ratings = as.data.frame(ratings))
}

#' Example three-round Fuzzy Delphi study
#'
#' [example_fdelphi()] is round 1. In round 2 the same 8 experts rate the
#' same 10 factors again after seeing the group feedback, and most ratings
#' move towards the group view. In round 3 only one rating changes, so the
#' panel is stable. Illustrative only.
#' @return list(factors, experts, ratings = list of 3 rating data frames).
#' @export
example_fdelphi_rounds <- function() {
  ex <- example_fdelphi()
  r2 <- rbind(
    E1 = c(5, 5, 4, 4, 4, 5, 4, 2, 3, 2),
    E2 = c(5, 4, 4, 4, 4, 5, 4, 2, 3, 2),
    E3 = c(5, 5, 4, 4, 4, 5, 4, 2, 3, 2),
    E4 = c(5, 4, 4, 4, 4, 5, 4, 2, 3, 3),
    E5 = c(5, 5, 4, 4, 4, 5, 4, 3, 2, 2),
    E6 = c(5, 5, 4, 4, 4, 4, 4, 2, 3, 2),
    E7 = c(4, 4, 4, 4, 3, 5, 4, 2, 3, 2),
    E8 = c(5, 5, 4, 4, 4, 5, 4, 2, 3, 2))
  colnames(r2) <- ex$factors$id
  r3 <- r2
  r3["E7", "F1"] <- 5
  ex$ratings <- list(`Round 1` = ex$ratings, `Round 2` = as.data.frame(r2),
                     `Round 3` = as.data.frame(r3))
  ex
}

#' Example AHP study (4 criteria, 2 sub-criteria, 3 alternatives, 3 experts)
#' @export
example_ahp <- function() {
  criteria <- data.frame(id = paste0("C", 1:4), name = c("Cost", "Quality", "Delivery", "Flexibility"),
                         stringsAsFactors = FALSE)
  alternatives <- data.frame(id = paste0("A", 1:3), name = c("Supplier A", "Supplier B", "Supplier C"),
                             stringsAsFactors = FALSE)
  up <- function(v, ids) {
    n <- length(ids); m <- matrix(NA_character_, n, n, dimnames = list(ids, ids))
    m[upper.tri(m)] <- NA
    k <- 0
    for (i in 1:(n - 1)) for (j in (i + 1):n) { k <- k + 1; m[i, j] <- v[k] }
    diag(m) <- "1"
    m
  }
  subcriteria <- data.frame(id = c("C2.1", "C2.2"), name = c("Product quality", "Service quality"),
                            parent = "C2", stringsAsFactors = FALSE)
  cid <- criteria$id; aid <- alternatives$id; sid <- subcriteria$id
  crit <- list(
    E1 = up(c("3", "5", "7", "3", "5", "3"), cid),
    E2 = up(c("2", "4", "6", "3", "4", "2"), cid),
    E3 = up(c("1/2", "3", "5", "5", "7", "3"), cid))
  alt <- list(
    C1 = list(E1 = up(c("3", "5", "2"), aid), E2 = up(c("2", "4", "3"), aid), E3 = up(c("3", "6", "2"), aid)),
    C2.1 = list(E1 = up(c("1/3", "1/2", "2"), aid), E2 = up(c("1/4", "1/2", "3"), aid), E3 = up(c("1/3", "1", "3"), aid)),
    C2.2 = list(E1 = up(c("1/2", "2", "3"), aid), E2 = up(c("1", "2", "2"), aid), E3 = up(c("1/2", "1", "3"), aid)),
    C3 = list(E1 = up(c("2", "1/2", "1/3"), aid), E2 = up(c("1", "1/3", "1/4"), aid), E3 = up(c("2", "1/2", "1/4"), aid)),
    C4 = list(E1 = up(c("1/2", "1/3", "1/2"), aid), E2 = up(c("1", "1/2", "1/2"), aid), E3 = up(c("1/2", "1/4", "1/3"), aid)))
  sub <- list(C2 = list(E1 = up("3", sid), E2 = up("2", sid), E3 = up("4", sid)))
  list(criteria = criteria, subcriteria = subcriteria, alternatives = alternatives,
       experts = data.frame(id = c("E1", "E2", "E3"), name = paste("Expert", 1:3), stringsAsFactors = FALSE),
       crit_mats = crit, sub_mats = sub, alt_mats = alt)
}

#' Example ISM / TISM study (8 factors, 1 expert panel SSIM)
#' @export
example_ism <- function() {
  factors <- data.frame(
    id = paste0("F", 1:8),
    name = c("Lack of top management support", "Lack of financial resources",
             "Lack of skilled workforce", "Inadequate IT infrastructure",
             "Resistance to change", "Lack of government policy",
             "Poor supplier collaboration", "Low customer awareness"),
    stringsAsFactors = FALSE)
  ids <- factors$id
  s <- matrix("", 8, 8, dimnames = list(ids, ids))
  vals <- list(
    c("V", "V", "V", "V", "A", "V", "O"),
    c("V", "V", "O", "A", "V", "O"),
    c("X", "V", "O", "V", "O"),
    c("O", "O", "V", "O"),
    c("O", "V", "A"),
    c("O", "V"),
    c("O"))
  for (i in 1:7) s[i, (i + 1):8] <- vals[[i]]
  diag(s) <- "-"
  list(factors = factors,
       experts = data.frame(id = "Panel", name = "Expert panel consensus", stringsAsFactors = FALSE),
       ssims = list(Panel = s))
}
