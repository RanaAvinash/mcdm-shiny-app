cons <- function(w, ids) { A <- outer(w, w, "/"); dimnames(A) <- list(ids, ids); A }

test_that("AHP with sub-criteria gives the hand-computed global scores", {
  crit <- cons(c(0.75, 0.25), c("C1", "C2"))
  sub <- list(C1 = list(cons(c(0.8, 0.2), c("S1", "S2"))))
  alts <- list(S1 = list(cons(c(0.8, 0.2), c("X", "Y"))),
               S2 = list(cons(c(0.5, 0.5), c("X", "Y"))),
               C2 = list(cons(c(0.25, 0.75), c("X", "Y"))))
  for (fun in list(ahp_run, function(...) ahp_run(..., aggregation = "AIP"))) {
    r <- fun(list(crit), alts, subcriteria = sub)
    expect_equal(unname(r$leaf_weights), c(0.6, 0.15, 0.25), tolerance = 1e-9)
    expect_equal(names(r$leaf_weights), c("S1", "S2", "C2"))
    x <- 0.6 * 0.8 + 0.15 * 0.5 + 0.25 * 0.25
    expect_equal(unname(r$global), c(x, 1 - x), tolerance = 1e-9)
    expect_equal(unname(r$alt_local[, "C1"]), c(0.74, 0.26), tolerance = 1e-9)
    expect_equal(r$subcriteria$global_weight, c(0.6, 0.15), tolerance = 1e-9)
    expect_equal(r$sub_consistency$CR, 0, tolerance = 1e-9)
    s <- ahp_sensitivity(r$criteria_weights, r$alt_local)
    expect_equal(nrow(s), 2 * 21 * 2)
  }
})

test_that("Fuzzy AHP handles sub-criteria", {
  crit <- ahp_complete(matrix(c(1, 3, NA, 1), 2, byrow = TRUE, dimnames = list(c("C1", "C2"), c("C1", "C2"))))
  sub <- list(C2 = list(E1 = ahp_complete(matrix(c(1, 5, NA, 1), 2, byrow = TRUE,
                                                  dimnames = list(c("S1", "S2"), c("S1", "S2"))))))
  alt <- ahp_complete(matrix(c(1, 2, NA, 1), 2, byrow = TRUE, dimnames = list(c("X", "Y"), c("X", "Y"))))
  r <- fahp_run(list(E1 = crit), list(C1 = list(E1 = alt), S1 = list(E1 = alt), S2 = list(E1 = t(alt))),
                subcriteria = sub)
  expect_equal(sum(r$leaf_weights), 1, tolerance = 1e-9)
  expect_equal(sum(r$global), 1, tolerance = 1e-9)
  expect_equal(nrow(r$subcriteria), 2)
})

test_that("missing leaf matrices and clashing ids are reported", {
  crit <- cons(c(0.75, 0.25), c("C1", "C2"))
  sub <- list(C1 = list(cons(c(0.5, 0.5), c("S1", "S2"))))
  expect_error(ahp_run(list(crit), list(C1 = list(cons(c(.5, .5), c("X", "Y")))), subcriteria = sub),
               "No alternatives matrices for S1")
  sub2 <- list(C1 = list(cons(c(0.5, 0.5), c("C2", "S2"))))
  expect_error(ahp_run(list(crit), subcriteria = sub2), "must all be different")
})
