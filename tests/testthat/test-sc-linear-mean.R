# sc_fit(hidden = integer(0)): the linear-mean model (hierarchical logit). With no hidden layer the
# fitted mean tastes are an affine function of the preprocessed covariates.

test_that("hidden = integer(0) fits a mean that is affine in the network inputs (simconjoint)", {
  skip_on_cran()
  des <- sconjoint::simconjoint_truth$design
  sim <- sconjoint::simconjoint
  A <- sim[sim$profile == 1, ]; B <- sim[sim$profile == 2, ]
  z <- A[!duplicated(A$id), ]
  Z <- cbind(age = z$age, ideology = z$ideology, female = z$female)
  x <- sc_data(A$chosen, sc_code(des, A, B), A$id, Z = Z, design = des)
  f <- sc_fit(x, q = 1L, folds = 1L, hidden = integer(0), seeds = 1L, control = list(max_epochs = 10L),
              nodes = 64L, check_nodes = 128L, heldout_nodes = 128L, verbose = FALSE)
  expect_s3_class(f, "sc_fit")
  expect_identical(f$settings$hidden, integer(0))
  g <- f$folds[["1"]]
  expect_length(g$network$weights, 1L)                       # one affine layer, no hidden layer
  expect_identical(dim(g$network$weights[[1L]]), c(ncol(Z), x$data$p))
  expect_true(all(is.finite(g$heldout[[1L]])))
  Zs <- .rum_preprocess_apply(g$preprocess, x$Z, x$data$ids)   # the network's inputs
  mu <- unname(g$mu_all)
  # regression of every fitted mean taste on the inputs: R^2 = 1
  res <- stats::lm.fit(cbind(1, Zs), mu)$residuals
  r2 <- 1 - colSums(res^2) / colSums(sweep(mu, 2L, colMeans(mu))^2)
  expect_true(all(r2 > 1 - 1e-10))
  # and the affine map is the network's own weights and bias
  expect_equal(mu, unname(sweep(Zs %*% g$network$weights[[1L]], 2L, g$network$biases[[1L]], "+")), tolerance = 1e-12)
})

test_that("a hidden layer makes the mean nonlinear in the inputs (the check has power)", {
  skip_on_cran()
  x <- .sc_toy_data(n = 30L)
  f <- sc_fit(x, q = 1L, folds = 1L, hidden = 4L, seeds = 1L, control = list(max_epochs = 10L),
              nodes = 64L, check_nodes = 128L, heldout_nodes = 128L, verbose = FALSE)
  g <- f$folds[["1"]]; Zs <- .rum_preprocess_apply(g$preprocess, x$Z, x$data$ids); mu <- unname(g$mu_all)
  res <- stats::lm.fit(cbind(1, Zs), mu)$residuals
  expect_gt(max(abs(res)), 1e-6)
})

test_that("the linear-mean fit runs through states, estimates, posteriors and the compact file", {
  skip_on_cran()
  x <- .sc_toy_data(n = 30L)
  f <- sc_fit(x, q = 1L, hidden = integer(0), seeds = 1L, control = list(max_epochs = 10L),
              nodes = 64L, check_nodes = 128L, heldout_nodes = 128L, verbose = FALSE)
  for (g in f$folds) {
    Zs <- .rum_preprocess_apply(g$preprocess, x$Z, x$data$ids)
    expect_lt(max(abs(stats::lm.fit(cbind(1, Zs), unname(g$mu_all))$residuals)), 1e-10)
  }
  st <- sc_states(f, M = 6L, ny = 2L, info_nodes = 64L, score_nodes = 128L)
  e <- sc_estimate(st, list(sc_mean("top", "tax6_linear"), sc_share("top share", "tax6_linear")))
  expect_true(all(is.finite(e$estimate)))
  expect_s3_class(sc_posterior(st, respondents = 1:3, nodes = 256), "sc_posterior")
  file <- tempfile(fileext = ".rds"); on.exit(unlink(file))
  sc_save(st, file); st2 <- sc_load(file)
  expect_identical(st2$fits$settings$hidden, integer(0))
  net <- st2$fits$folds[[1L]]$network
  Zs <- .rum_preprocess_apply(st2$fits$folds[[1L]]$preprocess, st2$data$Z, st2$data$data$ids)
  expect_equal(unname(rum_dnn_gaussian_forward(net, Zs)), unname(st$folds[[1L]]$mu))
})
