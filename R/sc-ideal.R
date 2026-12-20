# sc_ideal() and sc_br_ideal(): the most-preferred level of an attribute on the experiment's menu.
#
# For a respondent with tastes b = mu_i + Lambda u, u ~ N(0, I_q), the utility of menu level r is
# a_r' b, with a_r the coded features of level r (row r of `levels`). The respondent's most-preferred
# level is the r with the largest a_r' b. The function integrates the indicator of each level being the
# largest over the respondent's fitted taste law (the fit of the fold that held the respondent out) and
# averages over respondents. A fitted descriptive summary: no score correction and no interval.
#
# Integration. Only the differences between levels matter, so the loading enters through
# B = (A - 1 abar') Lambda (R x q, centred over levels). With B = P D Q' (singular values above a
# relative 1e-10 kept; r of them, at most min(q, R - 1)), a_r' Lambda u has the law of (P D z)_r with
# z ~ N(0, I_r). The draws z are the package's Owen-scrambled Sobol points (.rum_sobol_rule) through
# qnorm, each with its mirror -z; the same draws serve every respondent of a fold. r = 0 (no taste
# variation across the levels) is exact.

# Levels as an R x p matrix in the data's feature order. Columns named by features are matched by name
# (features not named get 0); unnamed columns must be all p features in order.
.sc_ideal_levels <- function(levels, ctx) {
  if (is.data.frame(levels)) levels <- as.matrix(levels)
  if (!is.matrix(levels) || !is.numeric(levels) || !all(is.finite(levels)))
    stop("levels must be a finite numeric matrix with one row per menu level", call. = FALSE)
  if (nrow(levels) < 2L) stop("levels needs at least two rows (menu levels)", call. = FALSE)
  fn <- ctx$feature_names; cn <- colnames(levels)
  if (is.null(cn)) {
    if (ncol(levels) != ctx$p)
      stop(sprintf("levels needs %d columns (one per coded feature), or columns named by features", ctx$p), call. = FALSE)
    A <- levels
  } else {
    bad <- setdiff(cn, fn)
    if (length(bad)) stop("unknown feature(s) in levels: ", paste(utils::head(bad, 5L), collapse = ", "), call. = FALSE)
    if (anyDuplicated(cn)) stop("levels names a feature more than once: ", paste(unique(cn[duplicated(cn)]), collapse = ", "), call. = FALSE)
    A <- matrix(0, nrow(levels), ctx$p); A[, match(cn, fn)] <- levels
  }
  dimnames(A) <- list(rownames(levels), fn)
  A
}

# Respondent groups: NULL (everyone, one group "all"), one weight specification (one group), or a named
# list of weight specifications (one group each; a NULL element is everyone). Each as `w` of sc_mean().
.sc_ideal_groups <- function(w, ctx) {
  one <- function(v) { v <- .sc_resolve_w(v, ctx); if (is.null(v)) rep(1, ctx$n) else v }
  if (is.list(w) && !is.data.frame(w)) {
    if (!length(w) || is.null(names(w)) || any(!nzchar(names(w))) || anyDuplicated(names(w)))
      stop("a list of weights needs distinct names (one group per element)", call. = FALSE)
    return(lapply(w, one))
  }
  stats::setNames(list(one(w)), if (is.null(w)) "all" else if (is.character(w) && length(w) == 1L) w else "weighted")
}

# Pr(level r has the highest utility) for every respondent: M (n x R) the mean utilities A mu_i, AL
# (R x q) the levels' loadings A Lambda. Exact ties (identical levels, or no taste variation) are split
# equally.
.sc_ideal_prob <- function(M, AL, nodes, seed) {
  n <- nrow(M); R <- ncol(M)
  split_top <- function(U) { top <- U == do.call(pmax, lapply(seq_len(R), function(r) U[, r])); top / rowSums(top) }
  B <- sweep(AL, 2L, colMeans(AL))
  sv <- svd(B); keep <- which(sv$d > 1e-10 * max(sv$d, 1e-300) & sv$d > 0)
  if (!length(keep)) return(split_top(M))
  r <- length(keep)
  z <- .rum_sobol_rule(r, ceiling(nodes / 2), seed, symmetric = "none")$u
  z <- rbind(z, -z)
  OFF <- z %*% (t(sv$u[, keep, drop = FALSE]) * sv$d[keep])            # G x R: P D z
  P <- matrix(0, n, R)
  for (i in seq_len(n)) P[i, ] <- colMeans(split_top(sweep(OFF, 2L, M[i, ], "+")))
  P
}

#' Most-preferred level of an attribute on the experiment's menu
#'
#' For an attribute whose levels enter utility through several coded
#' features (for example a tax rate with a linear and a squared term), each
#' respondent has a most-preferred level, the "ideal point" on the menu: the
#' level whose utility is highest given the respondent's tastes. `sc_ideal()`
#' reports how these most-preferred levels are distributed in the population:
#' the share of respondents for whom each menu level is the best one, the
#' shares whose best level is the lowest, an interior, or the highest level,
#' and the mean most-preferred level.
#'
#' Row `r` of `levels` holds the coded features of menu level `r`; a
#' respondent with tastes `beta` gets utility `levels[r, ] %*% beta` from it.
#' Features that do not change across the levels can be left out (or set to
#' zero): a term common to all levels does not change which is best. Features
#' of another attribute that moves with the level can be put in the same row.
#' In the tax application, for example, a plan's displayed revenue depends on
#' its rates, so the rows can carry the expected change in the revenue codes
#' along with the rate codes ([sc_br_ideal()] does this).
#'
#' The model gives each respondent a law of tastes, not one taste vector:
#' `beta_i = mu(Z_i) + Lambda u` with `u` standard normal. For each
#' respondent the function computes the probability, over that law, that each
#' level is the best one, using the fit of the fold that held the respondent
#' out (as [sc_fitted_law()] does), and then averages these probabilities over
#' respondents. The search is restricted to the rows of `levels`: with a
#' quadratic utility the unrestricted optimum may lie between or beyond the
#' menu's levels, where the experiment gives no evidence.
#'
#' The result is a fitted descriptive summary, like the curves of
#' [sc_fitted_law()] and the importance shares: it evaluates the fitted model
#' and has no one-step correction, standard error or confidence interval. The
#' integral over tastes uses fixed scrambled Sobol draws, so the result is
#' reproducible and does not use R's random-number state; with the default
#' `nodes` its numerical error is a few tenths of a percentage point at most.
#'
#' @param object Fold states from [sc_states()] or [sc_load()], covering every
#'   respondent (all folds; not built with `respondents`).
#' @param levels The menu: a numeric matrix with one row per level, in menu
#'   order (lowest first), and the coded features in columns. Either one
#'   column per coded feature in the data's order, or columns named by
#'   features (features not named are zero). At least two rows; row names
#'   label the levels.
#' @param values Optional numeric value of each level (for example the tax
#'   rates), for the mean most-preferred level.
#' @param w Optional respondent weights, as in [sc_mean()]: the name of a 0/1
#'   grouping variable, a vector with one weight per respondent, or a function
#'   of the data's `groups`. A **named list** of such weights gives one set of
#'   results per element (a `NULL` element is everyone), for example
#'   `list(all = NULL, Democrats = function(g) g$party == "Dem")`.
#' @param nodes Number of draws from each respondent's taste law.
#' @param seed Seed of the Sobol scrambling.
#' @return An object of class `sc_ideal`, a list with
#' \describe{
#'   \item{`shares`}{One row per group and level: `group`, `level` (the row
#'     of `levels`), `label`, `value` and `share`, the share of the group whose
#'     most-preferred level is that one. The shares of a group sum to one.}
#'   \item{`summary`}{One row per group: `n` (respondents with positive
#'     weight), `lowest`, `interior` and `highest` (the shares whose
#'     most-preferred level is the first row, a row in between, or the last
#'     row of `levels`) and `mean_value` (the mean most-preferred value; `NA`
#'     without `values`).}
#'   \item{`prob`}{An n x levels matrix: for each respondent (rows named by
#'     id), the probability over the respondent's fitted taste law that each
#'     level is the most preferred.}
#'   \item{`fold`}{Each respondent's held-out fold.}
#'   \item{`levels`, `values`, `settings`}{The menu as used (all features),
#'     the values, and the integration settings.}
#' }
#' @seealso [sc_br_ideal()] for the tax-rate menus of Ballard-Rosa, Martin and
#'   Scheve (2017); [sc_fitted_law()] for the law of one contrast.
#' @examples
#' \donttest{
#' fit <- sc_load(system.file("extdata", "toy_fit.rds", package = "sconjoint"))
#' if (!is.null(fit)) {
#'   # the top bracket's six rates, coded by the linear and quadratic columns
#'   rates <- c(5, 15, 25, 35, 45, 55)
#'   x <- (rates - mean(rates)) / 10
#'   lin <- x / sqrt(mean(x^2))
#'   quad <- x^2 - mean(x^2) - lin * mean(lin * x^2); quad <- quad / sqrt(mean(quad^2))
#'   menu <- cbind(tax6_linear = lin, tax6_quadratic = quad)
#'   sc_ideal(fit, menu, values = rates)
#' }
#' }
#' @export
sc_ideal <- function(object, levels, values = NULL, w = NULL, nodes = 4096L, seed = 20261114L) {
  object <- .sc_states_check(object, population = TRUE); ctx <- .sc_context(object$data)
  A <- .sc_ideal_levels(levels, ctx); R <- nrow(A)
  if (!is.null(values) && (!is.numeric(values) || length(values) != R || !all(is.finite(values))))
    stop(sprintf("values must be %d finite numbers (one per row of levels)", R), call. = FALSE)
  if (!is.numeric(nodes) || length(nodes) != 1L || !is.finite(nodes) || nodes < 2 || nodes != floor(nodes))
    stop("nodes must be one whole number >= 2", call. = FALSE)
  groups <- .sc_ideal_groups(w, ctx)
  labels <- rownames(A)
  if (is.null(labels)) labels <- if (is.null(values)) paste0("level", seq_len(R)) else as.character(values)
  n <- ctx$n
  P <- matrix(NA_real_, n, R, dimnames = list(ctx$data$ids, labels)); fold <- rep(NA_integer_, n)
  for (k in names(object$folds)) {
    f <- object$folds[[k]]; ii <- f$te
    L <- matrix(as.numeric(f$th$loading), ctx$p)
    P[ii, ] <- .sc_ideal_prob(unname(f$mu[ii, , drop = FALSE]) %*% t(A), unname(A) %*% L, nodes, seed)
    fold[ii] <- as.integer(f$k)
  }
  shares <- list(); summ <- list()
  for (g in names(groups)) {
    ww <- groups[[g]]; ww <- ww / sum(ww)
    s <- colSums(ww * P)
    shares[[g]] <- data.frame(group = g, level = seq_len(R), label = labels,
                              value = if (is.null(values)) NA_real_ else as.numeric(values), share = unname(s),
                              stringsAsFactors = FALSE)
    summ[[g]] <- data.frame(group = g, n = sum(ww > 0), lowest = s[[1L]], interior = sum(s[-c(1L, R)]),
                            highest = s[[R]],
                            mean_value = if (is.null(values)) NA_real_ else sum(s * values), stringsAsFactors = FALSE)
  }
  shares <- do.call(rbind, shares); summ <- do.call(rbind, summ); rownames(shares) <- rownames(summ) <- NULL
  structure(list(shares = shares, summary = summ, prob = P, fold = fold, levels = A,
                 values = if (is.null(values)) NULL else as.numeric(values),
                 settings = list(nodes = 2L * as.integer(ceiling(nodes / 2)), seed = as.integer(seed))),
            class = "sc_ideal")
}

#' @export
print.sc_ideal <- function(x, digits = 3, ...) {
  R <- nrow(x$levels)
  cat(sprintf("Most-preferred level over a menu of %d levels (fitted summary; shares of respondents)\n", R))
  wide <- t(vapply(split(x$shares, factor(x$shares$group, unique(x$shares$group))), function(z) z$share, numeric(R)))
  colnames(wide) <- x$shares$label[seq_len(R)]
  out <- cbind(data.frame(group = x$summary$group, n = x$summary$n), round(wide, digits),
               round(x$summary[, c("lowest", "interior", "highest")], digits))
  if (!is.null(x$values)) out$mean_value <- round(x$summary$mean_value, digits)
  print(out, row.names = FALSE)
  invisible(x)
}

#' Most-preferred tax rate of one bracket (Ballard-Rosa et al. 2017)
#'
#' The distribution of respondents' most-preferred rate for one income
#' bracket over that bracket's experimental menu, in the Ballard-Rosa, Martin
#' and Scheve (2017) application: [sc_ideal()] with the menu's rates coded by
#' the bracket's linear and quadratic columns. Utility is additive across
#' brackets, so the other brackets' rates do not change which rate of this
#' bracket is best when the displayed revenue is held fixed.
#'
#' A higher rate also raises the revenue category the experiment displays.
#' With `follow_revenue = TRUE`, each level's row adds the expected change in
#' the revenue codes that moving the rate from the bottom of the menu to that
#' level causes, averaged over the rate contexts respondents saw (the same
#' calculation as [sc_br_revenue_contrast()]). The most-preferred rate then
#' maximizes the respondent's utility from the rate and from the revenue it is
#' expected to display.
#'
#' Like [sc_ideal()], this is a fitted descriptive summary without standard
#' errors or intervals, and it is restricted to the rates on the menu.
#'
#' @inheritParams sc_ideal
#' @param bracket Bracket (1 = lowest income, 6 = highest).
#' @param profiles The recorded design, as in [sc_br_revenue_contrast()]:
#'   `list(A = , B = )` with the six rate columns. Needed only with
#'   `follow_revenue = TRUE`.
#' @param follow_revenue If `FALSE` (default), the displayed revenue is held
#'   fixed. If `TRUE`, it follows the revenue rule in expectation.
#' @return An object of class `sc_ideal` (see [sc_ideal()]); its `values` are
#'   the menu's rates in percent, and `settings` records the bracket and the
#'   revenue treatment.
#' @examples
#' \donttest{
#' fit <- sc_load(system.file("extdata", "toy_fit.rds", package = "sconjoint"))
#' if (!is.null(fit)) sc_br_ideal(fit, 6)
#' }
#' @export
sc_br_ideal <- function(object, bracket, profiles = NULL, follow_revenue = FALSE, w = NULL, nodes = 4096L,
                        seed = 20261114L) {
  if (!is.numeric(bracket) || length(bracket) != 1L || !bracket %in% 1:6)
    stop("bracket must be one of 1 to 6", call. = FALSE)
  j <- as.integer(bracket); menu <- .RUM_BR_MENUS[[j]]
  if (isTRUE(follow_revenue) && is.null(profiles))
    stop("follow_revenue = TRUE needs the recorded profiles (list(A = , B = ))", call. = FALSE)
  if (!inherits(object, "sc_states")) stop("expected fold states from sc_states() or sc_load()", call. = FALSE)
  if (!identical(object$data$data$feature_names, .RUM_BR_RECIPE$features))
    stop("sc_br_ideal() needs a fit with the 16 coded features of the BR design", call. = FALSE)
  A <- t(vapply(menu, function(r) sc_br_revenue_contrast(j, high = r, low = menu[1L], profiles = profiles,
                                                         follow_revenue = isTRUE(follow_revenue)),
                numeric(length(.RUM_BR_RECIPE$features))))
  dimnames(A) <- list(paste0(menu, "%"), .RUM_BR_RECIPE$features)
  out <- sc_ideal(object, A, values = menu, w = w, nodes = nodes, seed = seed)
  out$settings$bracket <- j; out$settings$follow_revenue <- isTRUE(follow_revenue)
  out
}
