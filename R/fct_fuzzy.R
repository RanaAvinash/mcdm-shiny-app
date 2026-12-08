# Triangular fuzzy number (TFN) helpers -------------------------------------
#
# A TFN is stored as a numeric vector c(l, m, u) with l <= m <= u.
# A matrix of TFNs is stored as a list of three numeric matrices
# list(l = ..., m = ..., u = ...), all with the same dimensions.

#' Defuzzify triangular fuzzy numbers by centre of area
#'
#' @param l,m,u Numeric vectors (or matrices) of lower, middle and upper values.
#' @return (l + m + u) / 3, with the same shape as the inputs.
#' @export
defuzz_coa <- function(l, m, u) {
  (l + m + u) / 3
}

#' Geometric mean that tolerates zeros
#'
#' @param x Numeric vector of non-negative values.
#' @param w Optional weights that sum to 1.
#' @return The (weighted) geometric mean; 0 if any value is 0.
#' @keywords internal
geo_mean <- function(x, w = NULL) {
  x <- as.numeric(x)
  if (any(is.na(x))) return(NA_real_)
  if (any(x < 0)) stop("Geometric mean needs non-negative values.")
  if (any(x == 0)) return(0)
  if (is.null(w)) w <- rep(1 / length(x), length(x))
  w <- w / sum(w)
  exp(sum(w * log(x)))
}

#' Reciprocal of a TFN matrix
#' @keywords internal
tfn_reciprocal <- function(l, m, u) {
  list(l = 1 / u, m = 1 / m, u = 1 / l)
}

#' Distance between two TFNs (vertex method)
#'
#' @param a,b Numeric vectors c(l, m, u).
#' @return sqrt(((al - bl)^2 + (am - bm)^2 + (au - bu)^2) / 3)
#' @export
tfn_distance <- function(a, b) {
  sqrt(sum((a - b)^2) / 3)
}

#' Format a TFN for display
#' @keywords internal
fmt_tfn <- function(l, m, u, digits = 3) {
  sprintf(paste0("(%.", digits, "f, %.", digits, "f, %.", digits, "f)"), l, m, u)
}
