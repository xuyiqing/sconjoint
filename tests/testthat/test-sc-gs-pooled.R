# The partisan-bias Graham-Svolik inputs, design law and per-respondent contest rows.
# Exact equality with the paper's own inputs (Jens Hainmueller's run of 2026-12-14) and with his
# design generator was checked when 0.5.0 was built (statsclaw-workspace run log 2026-12-15).

test_that("sc_example_data('gs_pooled') returns the paper's partisan-bias inputs", {
  ex <- sc_example_data("gs_pooled")
  expect_identical(ex$design, "gs_pooled")
  expect_identical(ex$data$n, 1587L)
  expect_identical(length(ex$data$y), 17284L)
  expect_identical(ex$data$feature_names, .RUM_GSP_FEATURES)
  expect_identical(max(ex$data$T), 11L)
  expect_identical(sum(ex$data$T == 11L), 1522L)
  expect_identical(sum(ex$groups$PL), 1364)
  expect_true(all(.RUM_GSP_RATINGS %in% names(ex$groups)))
  expect_false(anyNA(ex$groups[, .RUM_GSP_RATINGS]))
  gs <- sc_example_data("gs")
  expect_identical(gs$data$p, 30L)
  keep <- ex$data$ids
  expect_identical(ex$fold, gs$fold[match(keep, gs$data$ids)])
  for (k in 1:5) expect_identical(ex$validation[[k]], intersect(gs$validation[[k]], keep))
  expect_identical(sc_example_data()$design, "gs_pooled")
})

test_that("the gs_pooled design law codes eleven tasks from each respondent's ratings", {
  ex <- sc_example_data("gs_pooled")
  resp <- ex$groups[1:4, c("pid7", .RUM_GSP_RATINGS)]
  d <- .rum_draw_designs_crn("gs_pooled", resp = resp, M = 3L, seed = 5L)
  expect_identical(d$T, 11L)
  expect_length(d$designs, 4L)
  for (a in d$designs) {
    expect_identical(dim(a), c(3L, 11L, 5L))
    expect_identical(dimnames(a)[[3L]], .RUM_GSP_FEATURES)
    expect_true(all(a[, , 1:3] %in% -1:1))
  }
  expect_true(all(d$designs[[which(startsWith(d$keys, "I|"))]][, , c(1L, 3L)] == 0))   # independents
  expect_true(all(d$raw$dem < 15L))                                                       # no scandal
})

test_that("contests and AME rows given per respondent equal the shared-row versions", {
  st <- sc_test_states(n = 30L, p = 3L, q = 2L, seed = 7L)
  n <- st$data$data$n; fn <- st$data$data$feature_names
  D <- rbind(c(1, 0, 0), c(1, -1, .5)); colnames(D) <- fn
  same <- rep(list(D), n)
  a <- sc_estimate(st, list(sc_contest("shared", D, coef = c(.3, .7)),
                            sc_ame_rows("shared ame", D, coef = c(.5, -.5), side = c(1, -1))))
  b <- sc_estimate(st, list(sc_contest("by respondent", same, coef = c(.3, .7)),
                            sc_ame_rows("by respondent ame", same, coef = c(.5, -.5), side = c(1, -1))))
  expect_equal(b$estimate, a$estimate, tolerance = 1e-12)
  expect_equal(b$se, a$se, tolerance = 1e-12)
  # rows that differ across respondents, with per-respondent coefficients
  rows <- lapply(seq_len(n), function(i) if (i %% 2) D else D[1, , drop = FALSE])
  cf <- lapply(seq_len(n), function(i) if (i %% 2) c(.5, .5) else 1)
  sd <- lapply(seq_len(n), function(i) if (i %% 2) c(1, -1) else 1)
  e <- sc_estimate(st, sc_ame_rows("mixed", rows, coef = cf, side = sd))
  expect_true(is.finite(e$estimate))
  expect_error(sc_estimate(st, sc_ame_rows("bad", rows, coef = c(.5, .5), side = c(1, -1))), "as a list")
  expect_error(sc_estimate(st, sc_contest("bad", same[-1], coef = c(.5, .5))), "one matrix per respondent")
})
