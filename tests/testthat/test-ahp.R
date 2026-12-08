saaty3 <- matrix(c(1, 3, 5, 1/3, 1, 3, 1/5, 1/3, 1), 3, byrow = TRUE,
                 dimnames = list(c("A", "B", "C"), c("A", "B", "C")))

test_that("AHP reproduces the textbook 3x3 example", {
  r <- ahp_weights(saaty3)
  expect_equal(unname(round(r$weights, 4)), c(0.6370, 0.2583, 0.1047))
  expect_equal(round(r$lambda_max, 4), 3.0385)
  expect_equal(round(r$CR, 3), 0.033)
})

test_that("a perfectly consistent matrix has CR = 0 and exact weights", {
  w <- c(0.5, 0.3, 0.2)
  A <- outer(w, w, "/")
  for (m in c("eigen", "geometric")) {
    r <- ahp_weights(A, m)
    expect_equal(unname(r$weights), w, tolerance = 1e-9)
    expect_equal(r$CR, 0, tolerance = 1e-9)
  }
})

test_that("upper triangle input is completed as reciprocal", {
  U <- matrix(c(NA, "3", "1/5", NA, NA, "2", NA, NA, NA), 3, byrow = TRUE)
  A <- ahp_complete(U)
  expect_equal(diag(A), c(1, 1, 1))
  expect_equal(A[3, 1], 5)
  expect_equal(A[2, 1] * A[1, 2], 1)
  expect_length(ahp_validate(A), 0)
  expect_true(any(grepl("not on the Saaty", ahp_validate(ahp_complete(matrix(c(1, 2.5, NA, 1), 2))))))
})

test_that("group aggregation and full run with alternatives", {
  e1 <- saaty3
  e2 <- ahp_complete(matrix(c(1, 5, 7, NA, 1, 3, NA, NA, 1), 3, byrow = TRUE,
                            dimnames = dimnames(saaty3)))
  agg <- ahp_aggregate(list(e1, e2))
  expect_equal(agg[1, 2], sqrt(15))
  expect_equal(agg[2, 1] * agg[1, 2], 1, tolerance = 1e-12)
  alt <- matrix(c(1, 3, NA, 1), 2, byrow = TRUE, dimnames = list(c("X", "Y"), c("X", "Y")))
  res <- ahp_run(list(E1 = e1, E2 = e2),
                 alternatives = list(A = list(alt, alt), B = list(t(alt), t(alt)), C = list(alt, alt)))
  expect_equal(sum(res$global), 1, tolerance = 1e-9)
  expect_equal(nrow(res$per_expert), 2)
  expect_equal(res$ranking$alternative[1], "X")
  s <- ahp_sensitivity(res$criteria_weights, res$alt_local)
  expect_true(all(abs(tapply(s$score, paste(s$criterion, s$weight), sum) - 1) < 1e-9))
  aip <- ahp_run(list(e1, e2), aggregation = "AIP")
  expect_equal(sum(aip$criteria_weights), 1)
})

test_that("inconsistent matrices get a revision hint", {
  A <- ahp_complete(matrix(c(1, 9, 1/9, NA, 1, 9, NA, NA, 1), 3, byrow = TRUE,
                           dimnames = list(c("A", "B", "C"), c("A", "B", "C"))))
  r <- ahp_run(list(A))
  expect_gt(r$criteria$CR, 0.1)
  expect_false(is.null(r$hint))
})
