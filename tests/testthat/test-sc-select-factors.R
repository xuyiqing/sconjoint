# Training-only factor selection: sc_fit(q = several), mixed ranks through states, estimates and files.

test_that("sc_fit picks each fold's q by validation loss and the pipeline handles mixed q", {
  skip_on_cran()
  x <- .sc_toy_data(n = 30L)
  ctl <- list(max_epochs = 5L)
  f <- sc_fit(x, q = 1:2, hidden = 3L, seeds = 1L, control = ctl, nodes = 32L, check_nodes = 64L,
              heldout_nodes = 64L, verbose = FALSE)
  sel <- f$selection
  expect_identical(nrow(sel), 4L)
  for (k in unique(sel$fold)) {
    s <- sel[sel$fold == k, ]
    expect_identical(sum(s$selected), 1L)
    expect_identical(s$q[s$selected], s$q[which.min(s$validation_loss)])
    expect_identical(f$folds[[as.character(k)]]$q, s$q[s$selected])
  }
  # the same fits run separately combine to the same choice
  f1 <- sc_fit(x, q = 1L, hidden = 3L, seeds = 1L, control = ctl, nodes = 32L, check_nodes = 64L,
               heldout_nodes = 64L, verbose = FALSE)
  f2 <- sc_fit(x, q = 2L, hidden = 3L, seeds = 1L, control = ctl, nodes = 32L, check_nodes = 64L,
               heldout_nodes = 64L, verbose = FALSE)
  g <- sc_select_factors(list(f1, f2))
  expect_equal(g$selection$validation_loss, sel$validation_loss)
  expect_identical(unname(g$q), unname(f$q))
  # force mixed ranks: fold 1 at q = 1, fold 2 at q = 2
  m <- f2; m$folds[["1"]] <- f1$folds[["1"]]; m$q <- c(`1` = 1L, `2` = 2L)
  st <- sc_states(m, M = 4L, ny = 2L, info_nodes = 32L, score_nodes = 32L)
  expect_output(print(st), "q = 1,2 by fold")
  tl <- list(sc_mean("m", "tax6_linear"))
  e <- sc_estimate(st, tl)
  expect_true(is.finite(e$estimate))
  file <- tempfile(fileext = ".rds"); on.exit(unlink(file))
  sc_save(st, file); st2 <- sc_load(file)
  expect_identical(st2$q, st$q)
  expect_identical(sc_estimate(st2, tl)$estimate, e$estimate)
  expect_error(sc_select_rank(list(m, f2)), "one number of factors")
})
