test_that("Fuzzy Delphi reproduces a hand-worked example", {
  r <- data.frame(F1 = c(5, 4, 4), F2 = c(2, 3, 2), row.names = c("E1", "E2", "E3"))
  res <- fdelphi_run(r, fdelphi_scale("5"), threshold = 0.7)
  tb <- res$table
  expect_equal(tb$l[1], 0.5)
  expect_equal(tb$m[1], (1 * 0.75 * 0.75)^(1 / 3), tolerance = 1e-9)
  expect_equal(tb$u[1], 1)
  expect_equal(tb$score[1], (0.5 + (0.5625)^(1 / 3) + 1) / 3, tolerance = 1e-9)
  expect_equal(tb$decision, c("Accept", "Reject"))
  expect_equal(unname(res$distances[, 1]),
               c(sqrt(2 * (1 / 6)^2 / 3), sqrt(2 * (1 / 12)^2 / 3), sqrt(2 * (1 / 12)^2 / 3)),
               tolerance = 1e-9)
  expect_equal(tb$pct_agree[1], 1)
})

test_that("labels and codes give the same result", {
  r1 <- data.frame(F1 = c(5, 4, 3), F2 = c(1, 2, 2))
  r2 <- data.frame(F1 = c("Very high", "high", "Medium"), F2 = c("Very low", "Low", "low"))
  expect_equal(fdelphi_run(r1)$table, fdelphi_run(r2)$table)
})

test_that("invalid ratings are reported, not crashed on", {
  r <- data.frame(F1 = c(5, 9, NA), F2 = c("High", "Great", "Low"))
  errs <- fdelphi_validate(r, fdelphi_scale("5"))
  expect_true(any(grepl("Missing rating", errs)))
  expect_true(any(grepl("'9'", errs)))
  expect_true(any(grepl("'Great'", errs)))
  expect_error(fdelphi_run(r))
})

test_that("aggregation options and consensus rule work", {
  r <- data.frame(F1 = c(5, 5, 1, 1))
  a <- fdelphi_run(r, aggregation = "average", threshold = 0.5)$table
  expect_equal(a$l, mean(c(0.75, 0.75, 0, 0)))
  b <- fdelphi_run(r, aggregation = "average", threshold = 0.3, require_consensus = TRUE)$table
  expect_false(b$consensus)
  expect_equal(b$decision, "Reject")
  s <- fdelphi_sensitivity(fdelphi_run(r, threshold = 0.5), thresholds = c(0.3, 0.9))
  expect_equal(nrow(s), 2)
})
