ids <- paste0("F", 1:4)
ssim4 <- matrix("", 4, 4, dimnames = list(ids, ids))
ssim4[1, 2] <- "V"; ssim4[1, 3] <- "O"; ssim4[1, 4] <- "O"
ssim4[2, 3] <- "V"; ssim4[2, 4] <- "A"; ssim4[3, 4] <- "o"

test_that("SSIM converts to the initial reachability matrix", {
  R <- ssim_to_irm(ssim4)
  expect_equal(unname(R[1, ]), c(1, 1, 0, 0))
  expect_equal(unname(R[4, ]), c(0, 1, 0, 1))
  expect_equal(unname(diag(R)), rep(1, 4))
})

test_that("ISM gives the hand-worked closure, levels and powers", {
  res <- ism_run(ssim4)
  expect_true(res$transitive["F1", "F3"])
  expect_true(res$transitive["F4", "F3"])
  expect_equal(sum(res$transitive), 2)
  expect_equal(unname(res$levels), c(3, 2, 1, 3))
  expect_equal(res$power$driving, c(3, 2, 1, 3))
  expect_equal(res$power$dependence, c(1, 3, 4, 1))
  expect_equal(nrow(res$edges), 3)
  expect_length(ism_check(res), 0)
  expect_equal(frm_display(res$frm, res$transitive)["F1", "F3"], "1*")
})

test_that("closure matches igraph reachability on random matrices", {
  set.seed(42)
  for (k in 1:20) {
    n <- sample(3:9, 1)
    R <- matrix(rbinom(n * n, 1, 0.25), n); diag(R) <- 1
    dimnames(R) <- list(paste0("F", 1:n), paste0("F", 1:n))
    F <- ism_closure(R)$frm
    g <- igraph::graph_from_adjacency_matrix(R, mode = "directed", diag = FALSE)
    expect_equal(unname(F), unname(is.finite(igraph::distances(g, mode = "out")) * 1L))
    lv <- ism_levels(F)
    expect_false(any(is.na(lv$levels)))
    res <- list(frm = F, levels = lv$levels, edges = ism_digraph_edges(R, F))
    expect_length(ism_check(res), 0)
  }
})

test_that("cycles share a level and get a mutual edge", {
  s <- matrix("", 3, 3, dimnames = list(c("A", "B", "C"), c("A", "B", "C")))
  s[1, 2] <- "X"; s[1, 3] <- "V"; s[2, 3] <- "O"
  res <- ism_run(s)
  expect_equal(res$levels[["A"]], res$levels[["B"]])
  expect_true(any(res$edges$type == "mutual"))
  expect_length(ism_check(res), 0)
})

test_that("group SSIM keeps links reported by at least half the experts", {
  s2 <- ssim4; s2[1, 2] <- "O"
  s3 <- ssim4; s3[1, 2] <- "O"
  R <- ssim_group_irm(list(ssim4, s2, s3), threshold = 0.5)
  expect_equal(R[1, 2], 0L)
  R2 <- ssim_group_irm(list(ssim4, s2), threshold = 0.5)
  expect_equal(R2[1, 2], 1L)
})

test_that("bad SSIM entries are reported", {
  s <- ssim4; s[1, 2] <- "Z"; s[2, 3] <- ""
  errs <- ssim_validate(s)
  expect_length(errs, 2)
  expect_error(ssim_to_irm(s))
})

test_that("MICMAC classifies the worked example", {
  res <- ism_run(ssim4)
  mm <- micmac_run(res$frm)
  expect_equal(mm$cluster, c("IV. Independent (driving)", "II. Dependent", "II. Dependent",
                             "IV. Independent (driving)"))
  expect_true(mm$on_boundary[2])
  mm2 <- micmac_run(res$frm, tie = "high")
  expect_equal(mm2$cluster[2], "III. Linkage")
})

test_that("TISM keeps interpretations and significant transitive links", {
  res <- ism_run(ssim4)
  links <- tism_links(res)
  expect_equal(sum(links$link_type == "Digraph"), 3)
  expect_equal(sum(links$link_type == "Transitive"), 2)
  interp <- data.frame(from = c("F1", "F2", "F4", "F1"), to = c("F2", "F3", "F2", "F3"),
                       keep = c("Y", "Y", "Y", "Y"),
                       interpretation = c("funds", "enables", "", "via F2"))
  links <- tism_merge(links, interp)
  t <- tism_run(res, links)
  expect_equal(nrow(t$edges), 4)
  expect_equal(sum(t$edges$type == "transitive"), 1)
  expect_equal(t$interpretive_matrix["F1", "F2"], "funds")
  expect_length(t$messages, 1)
  expect_match(t$messages, "F4 -> F2")
})
