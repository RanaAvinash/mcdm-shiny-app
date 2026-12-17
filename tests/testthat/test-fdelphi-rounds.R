sc <- fdelphi_scale("5")
mk <- function(r, label) fdelphi_round(r, fdelphi_run(r, sc), sc, label)

test_that("round comparison counts changed experts and score moves", {
  r1 <- data.frame(F1 = c(5, 5, 4, 4), F2 = c(2, 3, 2, 3), row.names = paste0("E", 1:4))
  r2 <- r1; r2["E4", "F1"] <- 5            # 1 of 4 experts changes F1
  cmp <- fdelphi_rounds_compare(list(mk(r1, "R1"), mk(r2, "R2")), score_tol = 0.1, change_tol = 0.15)
  ch <- cmp$changes
  expect_equal(ch$pct_changed[ch$factor == "F1"], 0.25)
  expect_equal(ch$pct_changed[ch$factor == "F2"], 0)
  expect_false(ch$stable[ch$factor == "F1"])  # 25% > 15%
  expect_true(ch$stable[ch$factor == "F2"])
  s1 <- fdelphi_run(r1, sc)$table$score[1]; s2 <- fdelphi_run(r2, sc)$table$score[1]
  expect_equal(ch$score_change[ch$factor == "F1"], s2 - s1)
  expect_false(cmp$stable_all)
  # a looser rule makes both stable
  expect_true(fdelphi_rounds_compare(list(mk(r1, "R1"), mk(r2, "R2")), 0.2, 0.3)$stable_all)
})

test_that("dropped and new factors and experts are handled", {
  r1 <- data.frame(F1 = c(5, 5, 4), F2 = c(2, 3, 2), row.names = c("E1", "E2", "E3"))
  r2 <- data.frame(F1 = c(5, 5, 4), F3 = c(4, 4, 4), row.names = c("E1", "E2", "E9"))
  cmp <- fdelphi_rounds_compare(list(mk(r1, "R1"), mk(r2, "R2")))
  expect_equal(rownames(cmp$scores), c("F1", "F2", "F3"))
  expect_true(is.na(cmp$scores["F2", "R2"]) && is.na(cmp$scores["F3", "R1"]))
  ch <- cmp$changes
  expect_equal(ch$factor, "F1")
  expect_equal(ch$experts_compared, 2)       # E3 and E9 are not in both rounds
  expect_true(is.na(cmp$latest$stable[cmp$latest$factor == "F3"]))
  expect_false(cmp$stable_all)
  expect_error(fdelphi_rounds_compare(list(mk(r1, "R1"), mk(r2, "R1"))), "different")
})

test_that("label and code ratings compare as the same answer", {
  r1 <- data.frame(F1 = c("5", "4", "4"), row.names = c("E1", "E2", "E3"))
  r2 <- data.frame(F1 = c("Very high", "High", "4"), row.names = c("E1", "E2", "E3"))
  cmp <- fdelphi_rounds_compare(list(mk(r1, "R1"), mk(r2, "R2")))
  expect_equal(cmp$changes$pct_changed, 0)
  expect_true(cmp$stable_all)
})

test_that("next-round factor choice", {
  ex <- example_fdelphi_rounds()
  rs <- lapply(names(ex$ratings), function(l) fdelphi_round(ex$ratings[[l]], fdelphi_run(ex$ratings[[l]], sc), sc, l, ex$factors))
  res <- rs[[1]]$result
  expect_equal(fdelphi_next_factors(res, "all"), ex$factors$id)
  expect_equal(fdelphi_next_factors(res, "accepted"), res$table$factor[res$table$decision == "Accept"])
  cmp2 <- fdelphi_rounds_compare(rs[1:2])
  expect_equal(fdelphi_next_factors(rs[[2]]$result, "not_stable", cmp2),
               cmp2$latest$factor[!cmp2$latest$stable])
  cmp3 <- fdelphi_rounds_compare(rs)
  expect_true(cmp3$stable_all)
  expect_length(fdelphi_next_factors(rs[[3]]$result, "not_stable", cmp3), 0)
  expect_s3_class(plot_fdelphi_rounds(cmp3, stats::setNames(ex$factors$name, ex$factors$id), 0.7), "ggplot")
})

test_that("next-round template round-trips through read_fdelphi", {
  ex <- example_fdelphi_rounds()
  r1 <- fdelphi_round(ex$ratings[[1]], fdelphi_run(ex$ratings[[1]], sc), sc, "Round 1", ex$factors)
  f <- tempfile(fileext = ".xlsx")
  write_template_fdelphi_round(f, r1, c("F1", "F3"), "Round 2", prefill = TRUE)
  expect_true(all(c("feedback", "previous_ratings", "ratings") %in% readxl::excel_sheets(f)))
  x <- read_fdelphi(f)
  expect_equal(names(x$ratings), c("F1", "F3"))
  expect_equal(x$factors$name, ex$factors$name[c(1, 3)])
  expect_equal(as.numeric(x$ratings$F3), ex$ratings[[1]]$F3)
  fb <- readxl::read_excel(f, "feedback")
  expect_equal(fb$score, round(r1$result$table$score[c(1, 3)], 4))
  expect_error(write_template_fdelphi_round(f, r1, character()), "No factors")
})
