# sc_ideal() and sc_br_ideal(): most-preferred level over a menu, integrated over each respondent's
# fitted taste law at the held-out fold.

# A menu of five levels r = 1..5 through a linear and a squared feature (f3 does not move).
ideal_menu <- function() { r <- 1:5; cbind(f1 = r, f2 = r^2) }
# Fold states with planted means (same for everyone) and loading (p x q).
ideal_planted <- function(mu, loading, q = ncol(loading)) {
  st <- sc_test_states(n = 20L, p = 3L, q = q)
  for (k in names(st$folds)) {
    st$folds[[k]]$mu[] <- rep(mu, each = nrow(st$folds[[k]]$mu))
    st$folds[[k]]$th$loading <- if (q == 1L) drop(loading) else loading
  }
  st
}

test_that("shares sum to one, by respondent and by group", {
  st <- sc_test_states(n = 30L, p = 3L, q = 2L)
  a <- sc_ideal(st, ideal_menu(), values = 1:5, nodes = 512L)
  expect_s3_class(a, "sc_ideal")
  expect_equal(sum(a$shares$share), 1, tolerance = 1e-12)
  expect_equal(unname(rowSums(a$prob)), rep(1, 30), tolerance = 1e-12)
  expect_identical(rownames(a$prob), st$data$data$ids)
  expect_true(all(a$prob >= 0))
  s <- a$summary
  expect_equal(s$lowest + s$interior + s$highest, 1, tolerance = 1e-12)
  expect_equal(s$lowest, a$shares$share[1]); expect_equal(s$highest, a$shares$share[5])
  expect_equal(s$mean_value, sum(a$shares$share * 1:5))
  expect_true(s$mean_value >= 1 && s$mean_value <= 5)
  expect_equal(a$shares$share, unname(colMeans(a$prob)))
  expect_output(print(a), "Most-preferred level over a menu of 5 levels")
  # each respondent is evaluated at the fold that held them out
  expect_identical(a$fold, as.integer(st$data$fold))
  # groups: a named list of weights; each group's shares are the weighted mean of its respondents' rows
  g <- st$data$groups$g
  b <- sc_ideal(st, ideal_menu(), values = 1:5, nodes = 512L,
                w = list(all = NULL, in_g = "g", out_g = function(z) z$g == 0, half = ifelse(g == 1, .5, 2)))
  expect_identical(b$summary$group, c("all", "in_g", "out_g", "half"))
  expect_identical(b$summary$n, c(30L, sum(g == 1), sum(g == 0), 30L))
  for (k in b$summary$group) expect_equal(sum(b$shares$share[b$shares$group == k]), 1, tolerance = 1e-12)
  expect_equal(b$shares$share[b$shares$group == "all"], a$shares$share)
  expect_equal(b$shares$share[b$shares$group == "in_g"], unname(colMeans(a$prob[g == 1, , drop = FALSE])))
  wt <- ifelse(g == 1, .5, 2); wt <- wt / sum(wt)
  expect_equal(b$shares$share[b$shares$group == "half"], unname(colSums(wt * a$prob)))
  expect_equal(sc_ideal(st, ideal_menu(), nodes = 512L, w = "g")$shares$share, b$shares$share[b$shares$group == "in_g"])
})

test_that("planted cases with no taste variation have the known answer", {
  # concave, peak at -b1 / (2 b2) = 3.2: level 3 for everyone
  st <- ideal_planted(c(3.2, -.5, 7), matrix(0, 3, 2))
  a <- sc_ideal(st, ideal_menu(), values = 1:5)
  expect_equal(a$shares$share, c(0, 0, 1, 0, 0))
  expect_equal(c(a$summary$lowest, a$summary$interior, a$summary$highest, a$summary$mean_value), c(0, 1, 0, 3))
  # peak beyond the menu: the highest level; decreasing: the lowest
  expect_equal(sc_ideal(ideal_planted(c(6, -.5, 0), matrix(0, 3, 2)), ideal_menu())$shares$share, c(0, 0, 0, 0, 1))
  expect_equal(sc_ideal(ideal_planted(c(-1, -.5, 0), matrix(0, 3, 2)), ideal_menu())$shares$share, c(1, 0, 0, 0, 0))
  # convex, minimum at 2.9: the far end (level 1 has utility -2.4, level 5 has -2)
  expect_equal(sc_ideal(ideal_planted(c(-2.9, .5, 0), matrix(0, 3, 2)), ideal_menu())$shares$share, c(0, 0, 0, 0, 1))
  # an exact tie between two levels (peak at 2.5) is split equally
  expect_equal(sc_ideal(ideal_planted(c(2.5, -.5, 0), matrix(0, 3, 2)), ideal_menu())$shares$share, c(0, .5, .5, 0, 0))
})

test_that("convex utility never picks an interior level; concave utility with a random peak does", {
  # tastes vary in the linear term only; the squared term is positive for everyone: only the two ends
  L <- cbind(c(1.5, 0, .3), c(0, 0, .8))
  a <- sc_ideal(ideal_planted(c(-3, .5, 0), L), ideal_menu(), nodes = 2048L)
  expect_identical(a$summary$interior, 0)
  expect_gt(a$summary$lowest, .1); expect_gt(a$summary$highest, .1)
  expect_equal(a$summary$lowest + a$summary$highest, 1, tolerance = 1e-12)
  # concave with b1 = 3 + 1.5 u: the peak b1 is normal(3, 1.5); level r wins when the peak is in (r - .5, r + .5)
  b <- sc_ideal(ideal_planted(c(3, -.5, 0), L), ideal_menu(), nodes = 8192L)
  cut <- c(-Inf, 1.5, 2.5, 3.5, 4.5, Inf)
  expect_lt(max(abs(b$shares$share - diff(stats::pnorm(cut, 3, 1.5)))), 2e-3)
  # one taste factor (a loading vector) gives the same law
  b1 <- sc_ideal(ideal_planted(c(3, -.5, 0), matrix(c(1.5, 0, .3), 3, 1)), ideal_menu(), nodes = 8192L)
  expect_lt(max(abs(b1$shares$share - diff(stats::pnorm(cut, 3, 1.5)))), 2e-3)
})

test_that("sc_ideal() agrees with brute-force Monte Carlo over each fold's taste law", {
  st <- sc_test_states(n = 24L, p = 3L, q = 2L, seed = 5L)
  A <- cbind(ideal_menu(), f3 = c(0, .4, -.2, .3, 0))            # another feature moves with the level
  a <- sc_ideal(st, A, nodes = 8192L)
  mc <- matrix(NA_real_, 24L, 5L)
  withr::with_seed(99L, for (f in st$folds) {
    U <- matrix(stats::rnorm(1e5 * 2L), 1e5) %*% t(A %*% f$th$loading)
    for (i in f$te) mc[i, ] <- tabulate(max.col(sweep(U, 2L, drop(A %*% f$mu[i, ]), "+"), ties.method = "first"), 5L) / 1e5
  })
  expect_lt(max(abs(a$prob - mc)), .01)
  expect_lt(max(abs(a$shares$share - colMeans(mc))), .004)
  # reproducible, and R's random-number state is not used
  set.seed(1); r1 <- stats::runif(1); set.seed(1); a2 <- sc_ideal(st, A, nodes = 8192L); r2 <- stats::runif(1)
  expect_identical(a2$prob, a$prob); expect_identical(r1, r2)
})

test_that("levels are matched by name, and a shift common to all levels changes nothing", {
  st <- sc_test_states(n = 20L, p = 3L, q = 2L)
  A <- ideal_menu()
  a <- sc_ideal(st, A, nodes = 512L)
  full <- cbind(A, f3 = 0)
  expect_identical(sc_ideal(st, unname(full), nodes = 512L)$shares$share, a$shares$share)
  expect_identical(sc_ideal(st, as.data.frame(A[, 2:1]), nodes = 512L)$shares$share, a$shares$share)
  expect_identical(colnames(a$levels), st$data$data$feature_names)
  shifted <- sweep(full, 2L, c(.7, -2, 5), "+")
  expect_equal(sc_ideal(st, shifted, nodes = 512L)$prob, a$prob, tolerance = 1e-10)
  rownames(A) <- paste0("r", 1:5)
  expect_identical(sc_ideal(st, A, nodes = 512L)$shares$label, paste0("r", 1:5))
  expect_error(sc_ideal(st, cbind(f1 = 1:3, zz = 1:3)), "unknown feature")
  expect_error(sc_ideal(st, matrix(1, 3, 2)), "3 columns")
  expect_error(sc_ideal(st, A[1, , drop = FALSE]), "at least two rows")
  expect_error(sc_ideal(st, A, values = 1:4), "one per row")
  expect_error(sc_ideal(st, A, w = list(NULL, "g")), "distinct names")
  expect_error(sc_ideal(st, A, nodes = 1), "nodes")
  expect_error(sc_ideal(list(), A), "fold states")
})

test_that("sc_br_ideal() builds each bracket's menu from the BR coding", {
  st <- sc_load(system.file("extdata", "toy_fit.rds", package = "sconjoint"))
  a <- sc_br_ideal(st, 6, nodes = 512L)
  expect_identical(a$values, c(5, 15, 25, 35, 45, 55))
  expect_identical(a$shares$label, paste0(c(5, 15, 25, 35, 45, 55), "%"))
  expect_equal(sum(a$shares$share), 1, tolerance = 1e-12)
  expect_identical(a$settings$bracket, 6L); expect_false(a$settings$follow_revenue)
  # rows: the bracket's linear and quadratic codes relative to the lowest rate; nothing else moves
  map <- .RUM_BR_RECIPE$tax_maps[[6L]]
  expect_equal(unname(a$levels[, c("tax6_linear", "tax6_quadratic")]), unname(sweep(map, 2L, map[1L, ])))
  expect_true(all(a$levels[, setdiff(colnames(a$levels), c("tax6_linear", "tax6_quadratic"))] == 0))
  # the same answer from sc_ideal() with the raw codes (a common shift does not matter)
  expect_equal(sc_ideal(st, `colnames<-`(map, c("tax6_linear", "tax6_quadratic")), nodes = 512L)$prob, a$prob,
               tolerance = 1e-10, ignore_attr = TRUE)
  expect_identical(sc_br_ideal(st, 1, nodes = 512L)$values, c(0, 5, 15, 25))
  # revenue following the rule: the rows add the expected change in the revenue codes
  set.seed(8)
  prof <- lapply(1:2, function(s) {
    z <- as.data.frame(sapply(1:6, function(j) sample(.RUM_BR_MENUS[[j]], 40, TRUE))); names(z) <- .sc_br_rate_names; z })
  names(prof) <- c("A", "B")
  expect_error(sc_br_ideal(st, 6, follow_revenue = TRUE), "recorded profiles")
  b <- sc_br_ideal(st, 6, profiles = prof, follow_revenue = TRUE, nodes = 512L)
  expect_true(b$settings$follow_revenue)
  expect_equal(b$levels[, 1:12], a$levels[, 1:12])
  expect_equal(unname(b$levels[6, ]), unname(sc_br_revenue_contrast(6, profiles = prof)))
  expect_true(all(b$levels[1, ] == 0)); expect_gt(max(abs(b$levels[6, 13:16])), 0)
  expect_equal(sum(b$shares$share), 1, tolerance = 1e-12)
  expect_error(sc_br_ideal(st, 7), "bracket")
  expect_error(sc_br_ideal(sc_test_states(), 1), "BR design")
})
