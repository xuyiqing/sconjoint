# sc_learning(): prior (covariates only) against posterior (covariates and the respondent's choices).

# Data simulated from known parameters: n respondents, n_task tasks, three features, one taste factor.
learning_sim <- function(n = 150L, n_task = 16L, seed = 7L) {
  withr::with_seed(seed, {
    p <- 3L
    X <- matrix(sample(c(-1, 0, 1), n * n_task * p, TRUE), n * n_task, p, dimnames = list(NULL, c("a", "b", "c")))
    ix <- rep(seq_len(n), each = n_task); id <- sprintf("s%03d", ix)
    mu <- cbind(stats::rnorm(n, .8, .4), stats::rnorm(n, .2, .2), -.3)
    L <- matrix(c(.9, .4, -.3), p, 1L)
    beta <- mu + stats::rnorm(n) %o% L[, 1L]
    y <- stats::rbinom(n * n_task, 1, stats::plogis(.1 + rowSums(X * beta[ix, ]) + sqrt(.3) * stats::rnorm(n)[ix]))
    x <- sc_data(y, X, id, groups = data.frame(g = rep(c(1, 0), length.out = n)))
  })
  list(x = x, par = list(mu = mu, kappa = .1, loading = L, omega = .3))
}

test_that("with no choices the posterior is the prior: reduction 0", {
  st <- sc_test_states(n = 30L, p = 3L, q = 2L)
  l <- sc_learning(st, "f1", history = 0)
  expect_s3_class(l, "sc_learning")
  expect_identical(l$respondents$reduction, rep(0, 30))
  expect_identical(l$respondents$mean, l$respondents$prior_mean)
  expect_identical(l$respondents$sd, l$respondents$prior_sd)
  s <- l$summary
  expect_identical(unname(s[c("tasks", "reduction_mean", "reduction_q25", "reduction_median", "reduction_q75")]), rep(0, 5))
  expect_equal(s[["posterior_to_prior"]], 1)
  expect_equal(s[["var_posterior_means"]], s[["var_between"]]); expect_equal(s[["mean_posterior_var"]], s[["var_within"]])
})

test_that("the prior side is the fitted law at the held-out fold and the posterior side is sc_posterior()", {
  st <- sc_test_states(n = 30L, p = 3L, q = 2L)
  cc <- c(f1 = 1, f3 = -.5)
  l <- sc_learning(st, cc, nodes = 512)
  r <- l$respondents
  expect_identical(r$id, st$data$data$ids)
  expect_identical(r$fold, as.integer(st$data$fold))
  expect_equal(sum(r$weight), 1); expect_identical(r$tasks, rep(4L, 30))
  law <- sc_fitted_law(st, cc); law <- law[match(r$id, law$id), ]
  expect_equal(r$prior_mean, law$mean); expect_equal(r$prior_sd, law$sd)
  post <- sc_posterior(st, contrasts = rbind(contrast = c(1, 0, -.5)), nodes = 512)$contrasts
  expect_identical(r$mean, post$mean); expect_identical(r$sd, post$sd)
  expect_equal(r$reduction, 1 - post$sd^2 / post$prior_sd^2)
  # the law of total variance on the prior side, and the summary's definitions
  s <- l$summary
  expect_equal(s[["n"]], 30)
  expect_equal(s[["var_between"]], mean((r$prior_mean - mean(r$prior_mean))^2))
  expect_equal(s[["var_within"]], mean(r$prior_sd^2))
  expect_equal(s[["var_total"]], s[["var_between"]] + s[["var_within"]])
  expect_equal(s[["var_total"]], attr(sc_fitted_law(st, cc), "summary")[["sd"]]^2)
  expect_equal(s[["share_between"]], s[["var_between"]] / s[["var_total"]])
  expect_equal(s[["posterior_to_prior"]], mean(r$sd^2) / mean(r$prior_sd^2))
  expect_equal(s[["var_posterior_means"]], mean((r$mean - mean(r$mean))^2))
  expect_equal(s[["mean_posterior_var"]], mean(r$sd^2))
  expect_equal(s[["reduction_mean"]], mean(r$reduction))
  expect_equal(unname(s[c("reduction_q25", "reduction_median", "reduction_q75")]),
               unname(stats::quantile(r$reduction, c(.25, .5, .75))))
  expect_true(all(r$reduction <= 1))
  expect_output(print(l), "Learning from choices: 30 respondents")
  expect_true(l$settings$crossfit)
  expect_equal(unname(l$settings$contrast), c(1, 0, -.5))
})

test_that("weights select and weight respondents", {
  st <- sc_test_states(n = 30L, p = 3L, q = 1L)
  g <- st$data$groups$g
  full <- sc_learning(st, "f2", nodes = 512)
  sub <- sc_learning(st, "f2", w = "g", nodes = 512)
  expect_identical(sub$respondents$id, st$data$data$ids[g == 1])
  expect_equal(sub$respondents$reduction, full$respondents$reduction[g == 1])
  expect_equal(sub$summary[["reduction_mean"]], mean(full$respondents$reduction[g == 1]))
  wt <- 1 + g
  ww <- sc_learning(st, "f2", w = wt, nodes = 512)
  expect_true(ww$settings$weighted)
  expect_equal(ww$summary[["reduction_mean"]], stats::weighted.mean(full$respondents$reduction, wt))
  expect_equal(ww$summary[["var_within"]], stats::weighted.mean(full$respondents$prior_sd^2, wt))
  m <- stats::weighted.mean(full$respondents$prior_mean, wt)
  expect_equal(ww$summary[["var_between"]], stats::weighted.mean((full$respondents$prior_mean - m)^2, wt))
  expect_output(print(ww), "weighted")
  # weighted quantiles: integer weights act as repeated observations (midpoint rule), bounded by the data
  x <- c(3, 1, 2, 10); q <- .sc_wquantile(x, c(1, 2, 1, 1), c(0, .5, 1))
  expect_identical(q[c(1, 3)], c(1, 10)); expect_true(q[2] >= 1 && q[2] <= 3)
  expect_identical(.sc_wquantile(x, rep(2, 4), .5), stats::median(x))
})

test_that("more choices give a larger average reduction (data simulated from the model)", {
  sim <- learning_sim()
  red <- vapply(c(0L, 2L, 6L, 16L), function(h)
    sc_learning(sim$par, "a", data = sim$x, history = h, nodes = 1024)$summary[["reduction_mean"]], 0)
  expect_identical(red[1], 0)
  expect_true(all(diff(red) > 0))
  expect_true(all(red >= 0 & red < 1))
  full <- sc_learning(sim$par, "a", data = sim$x, nodes = 1024)
  expect_identical(full$summary[["reduction_mean"]], red[4])
  expect_null(full$respondents$fold)
  # the reduction lies in a sensible range: never above 1, positive on average, most respondents positive
  r <- full$respondents$reduction
  expect_true(all(r <= 1)); expect_gt(mean(r > 0), .9)
  expect_gt(full$summary[["posterior_to_prior"]], 0); expect_lt(full$summary[["posterior_to_prior"]], 1)
  # under the model, posterior means and posterior variances add up to the total variance (roughly: n = 150)
  s <- full$summary
  expect_equal(s[["var_posterior_means"]] + s[["mean_posterior_var"]], s[["var_total"]], tolerance = .25)
  expect_gt(s[["var_posterior_means"]], s[["var_between"]])
  # a contrast the factor does not load on has no prior variance: reduction NA
  par0 <- sim$par; par0$loading[2L, 1L] <- 0
  z <- sc_learning(par0, "b", data = sim$x, history = 4, nodes = 256)
  expect_true(all(is.na(z$respondents$reduction))); expect_true(is.na(z$summary[["reduction_mean"]]))
})

test_that("sc_learning() checks its inputs", {
  st <- sc_test_states(n = 20L, p = 3L, q = 1L)
  expect_error(sc_learning(st, c(0, 0, 0)), "not all zero")
  expect_error(sc_learning(st, "nope"), "unknown feature")
  expect_error(sc_learning(st, "f1", data = st$data), "only for a parameter list")
  expect_error(sc_learning(list(mu = 1), "f1"), "mu, kappa, loading and omega")
  sim <- learning_sim(n = 10L, n_task = 4L)
  expect_error(sc_learning(sim$par, "a"), "needs data")
  expect_error(sc_learning(st, "f1", w = rep(0, 20)), "not all zero")
})
