test_that("Buckley with a crisp scale equals geometric-mean AHP", {
  A <- matrix(c(1, 3, 5, 1/3, 1, 3, 1/5, 1/3, 1), 3, byrow = TRUE,
              dimnames = list(c("A", "B", "C"), c("A", "B", "C")))
  crisp <- fahp_scale(); crisp$l <- crisp$m; crisp$u <- crisp$m
  w <- fahp_buckley(fahp_fuzzify(A, crisp))
  expect_equal(w$weight, unname(ahp_weights(A, "geometric")$weights), tolerance = 1e-9)
})

test_that("Buckley fuzzy weights are ordered and normalised", {
  A <- ahp_complete(matrix(c(1, 3, 5, NA, 1, 3, NA, NA, 1), 3, byrow = TRUE))
  w <- fahp_buckley(fahp_fuzzify(A))
  expect_true(all(w$l <= w$m & w$m <= w$u))
  expect_equal(sum(w$weight), 1)
  expect_equal(order(-w$weight), 1:3)
})

test_that("reciprocal judgements use the reciprocal TFN", {
  A <- ahp_complete(matrix(c(1, 3, NA, 1), 2, byrow = TRUE))
  F <- fahp_fuzzify(A)
  expect_equal(c(F$l[2, 1], F$m[2, 1], F$u[2, 1]), c(1/4, 1/3, 1/2))
})

test_that("Chang's extent analysis matches a hand calculation", {
  A <- ahp_complete(matrix(c(1, 3, NA, 1), 2, byrow = TRUE, dimnames = list(c("P", "Q"), c("P", "Q"))))
  w <- fahp_chang(fahp_fuzzify(A))
  expect_equal(w$l[1], 3 / 6.5, tolerance = 1e-9)
  expect_equal(w$m[1], 4 / (16 / 3), tolerance = 1e-9)
  expect_equal(w$u[1], 5 / 4.25, tolerance = 1e-9)
  expect_equal(w$weight, c(1, 0))
  res <- fahp_run(list(A), method = "chang")
  expect_equal(res$zero_weights, "Q")
})

test_that("possibility degree follows Chang's definition", {
  expect_equal(possibility(c(1, 2, 3), c(0, 1, 2)), 1)
  expect_equal(possibility(c(0, 1, 2), c(3, 4, 5)), 0)
  expect_equal(possibility(c(1, 2, 4), c(2, 3, 4)), (2 - 4) / ((2 - 4) - (3 - 2)))
})

test_that("full Fuzzy AHP run with two experts and alternatives", {
  e1 <- matrix(c(1, 3, 5, NA, 1, 3, NA, NA, 1), 3, byrow = TRUE, dimnames = list(c("A", "B", "C"), c("A", "B", "C")))
  e2 <- matrix(c(1, 5, 7, NA, 1, 2, NA, NA, 1), 3, byrow = TRUE, dimnames = dimnames(e1))
  alt <- matrix(c(1, 3, NA, 1), 2, byrow = TRUE, dimnames = list(c("X", "Y"), c("X", "Y")))
  res <- fahp_run(list(e1, e2), alternatives = list(A = list(alt, alt), B = list(alt, alt), C = list(alt, alt)))
  expect_equal(sum(res$global), 1, tolerance = 1e-9)
  expect_lt(res$consistency$CR, 0.1)
  expect_equal(nrow(res$comparison), 3)
})
