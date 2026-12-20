# sc_learning(): how much of a respondent's estimate comes from that respondent's own choices.
#
# For a contrast c and respondent i, the model's law of c' beta_i before the choices are seen is normal
# with mean c' mu(Z_i) and variance c' Sigma c (Sigma = Lambda Lambda'): what the respondent's
# characteristics say. Conditioning on the respondent's choices gives the posterior (sc_posterior()), with
# its own mean and variance. The variance reduction 1 - Var(c' beta_i | Z_i, Y_i) / (c' Sigma c) is the
# share of the within-covariate taste variance that the respondent's own choices resolve. Population
# parameters are those of the fold that held the respondent out. Fitted descriptive summaries: they
# condition on the fitted parameters; no score correction and no interval.

# Weighted quantiles (midpoint rule, as .sc_post_interval); equal weights use stats::quantile().
.sc_wquantile <- function(x, w, probs) {
  ok <- is.finite(x) & w > 0; x <- x[ok]; w <- w[ok]
  if (!length(x)) return(rep(NA_real_, length(probs)))
  if (length(unique(w)) == 1L) return(unname(stats::quantile(x, probs)))
  o <- order(x); x <- x[o]; w <- w[o] / sum(w)
  if (length(x) == 1L) return(rep(x, length(probs)))
  stats::approx(cumsum(w) - .5 * w, x, xout = probs, rule = 2, ties = "ordered")$y
}

#' How much a respondent's choices add to what their characteristics predict
#'
#' For a taste contrast `c' beta`, compares what the model says about each
#' respondent before and after seeing that respondent's own choices. Before
#' the choices, a respondent with characteristics `Z_i` has the law of
#' everyone with those characteristics: mean `c' mu(Z_i)` and variance
#' `c' Sigma c`, with `Sigma = Lambda Lambda'` (the *prior*). The
#' respondent's choices update it to the *posterior* of [sc_posterior()]. The
#' **variance reduction**, one minus the posterior variance over the prior
#' variance, is the share of the remaining uncertainty about the respondent's
#' taste that their own choices remove: 0 when the choices add nothing to the
#' characteristics, 1 when they pin the taste down.
#'
#' The summary puts this in the population's terms with the law of total
#' variance. The variance of `c' beta` across respondents splits into a part
#' between respondents with different characteristics, `Var(c' mu(Z))`, and
#' the part among respondents with the same characteristics, `c' Sigma c`.
#' Characteristics account for the first part; only choices can inform the
#' second, and the variance reduction says how much of it they resolve. If
#' the model is right, the variance of the posterior means plus the mean
#' posterior variance equals the total variance, so comparing the two sums
#' is a rough check.
#'
#' Each respondent is evaluated at the fit of the fold that held them out, so
#' their own choices did not shape the parameters they are judged with. These
#' are fitted descriptive summaries, like the curves of [sc_fitted_law()]:
#' they condition on the fitted parameters and carry no one-step correction,
#' standard error or interval. A respondent's posterior variance can exceed
#' the prior variance (a negative reduction) when the choices are surprising
#' under the fitted model; under the model the reduction is nonnegative on
#' average.
#'
#' @param object Fold states from [sc_states()] or [sc_load()], or a fit from
#'   [sc_fit()]; or, for known or separately fitted parameters, a list with
#'   `mu`, `kappa`, `loading` and `omega` as in [sc_posterior()] (then give
#'   `data`).
#' @param c The contrast, as in [sc_mean()], [sc_share()] and
#'   [sc_fitted_law()]: feature name(s) or a numeric vector with one
#'   coefficient per coded feature (named vectors are matched by name).
#' @param w Optional respondent weights, as in [sc_mean()]. Respondents with
#'   zero weight are left out.
#' @param data The data from [sc_data()], only when `object` is a parameter
#'   list.
#' @param history Number of each respondent's first tasks to condition on:
#'   `NULL` (all tasks), one number, or one per respondent with positive
#'   weight. `0` gives the prior (reduction 0).
#' @param method,nodes,seed,... The integration of [sc_posterior()].
#' @return An object of class `sc_learning`, a list with
#' \describe{
#'   \item{`respondents`}{One row per respondent with positive weight: `id`,
#'     `fold` (for cross-fitted objects), `weight` (normalized to sum to one),
#'     `tasks` (choices conditioned on), `prior_mean` (`c' mu(Z_i)`),
#'     `prior_sd`, posterior `mean` and `sd`, and `reduction`
#'     (`1 - sd^2 / prior_sd^2`; `NA` when the prior variance is zero).}
#'   \item{`summary`}{A named vector: `n`; `tasks` (mean number of choices);
#'     `reduction_mean`, `reduction_q25`, `reduction_median` and
#'     `reduction_q75` (the mean and quartiles of the respondents'
#'     reductions); `posterior_to_prior` (the mean posterior variance divided
#'     by the mean prior variance); `var_between` (`Var(c' mu(Z))`),
#'     `var_within` (the mean of `c' Sigma c`), `var_total` (their sum) and
#'     `share_between` (`var_between / var_total`); `var_posterior_means`
#'     (the variance of the posterior means across respondents) and
#'     `mean_posterior_var`. Variances across respondents divide by n and all
#'     entries use the weights.}
#'   \item{`diagnostics`, `settings`}{As in [sc_posterior()]; `settings`
#'     also holds the contrast.}
#' }
#' @seealso [sc_posterior()] for the posterior itself; [sc_fitted_law()] for
#'   the prior law.
#' @examples
#' fit <- sc_load(system.file("extdata", "toy_fit.rds", package = "sconjoint"))
#' if (!is.null(fit)) sc_learning(fit, "tax6_linear", nodes = 1024)
#' @export
sc_learning <- function(object, c, w = NULL, data = NULL, history = NULL, method = c("adaptive", "quadrature"),
                        nodes = 4096, seed = 20261114, ...) {
  method <- match.arg(method)
  crossfit <- inherits(object, "sc_states") || inherits(object, "sc_fit")
  if (crossfit) {
    if (!is.null(data)) stop("data is only for a parameter list; fold states and fits use their own data", call. = FALSE)
    x <- object$data
  } else {
    if (!is.list(object) || !all(c("mu", "kappa", "loading", "omega") %in% names(object)))
      stop("object must be fold states, a fit, or a list with mu, kappa, loading and omega", call. = FALSE)
    if (!inherits(data, "sc_data")) stop("a parameter list needs data from sc_data()", call. = FALSE)
    x <- data
  }
  ctx <- .sc_context(x)
  cc <- .sc_resolve_cvec(c, ctx)
  if (!all(is.finite(cc)) || all(cc == 0)) stop("the contrast must be finite and not all zero", call. = FALSE)
  ww <- .sc_resolve_w(w, ctx)
  people <- if (is.null(ww)) seq_len(ctx$n) else which(ww > 0)
  C <- matrix(cc, 1L, dimnames = list("contrast", ctx$feature_names))
  post <- if (crossfit)
    sc_posterior(object, respondents = people, contrasts = C, history = history, method = method, nodes = nodes,
                 seed = seed, ...)
  else
    sc_posterior(object, x, respondents = people, contrasts = C, history = history, method = method, nodes = nodes,
                 seed = seed, ...)
  con <- post$contrasts; dg <- post$diagnostics
  wt <- if (is.null(ww)) rep(1, length(people)) else ww[people]
  wt <- wt / sum(wt)
  pv <- con$prior_sd^2; qv <- con$sd^2
  red <- ifelse(pv > 0, 1 - qv / pv, NA_real_)
  resp <- data.frame(id = con$id, stringsAsFactors = FALSE)
  if (!is.null(dg$fold)) resp$fold <- dg$fold
  resp <- cbind(resp, data.frame(weight = wt, tasks = dg$tasks, prior_mean = con$prior_mean, prior_sd = con$prior_sd,
                                 mean = con$mean, sd = con$sd, reduction = red))
  wvar <- function(v) sum(wt * (v - sum(wt * v))^2)
  ok <- is.finite(red); qs <- .sc_wquantile(red, wt, c(.25, .5, .75))
  vb <- wvar(con$prior_mean); vw <- sum(wt * pv)
  summ <- c(n = length(people), tasks = sum(wt * dg$tasks),
            reduction_mean = if (any(ok)) sum(wt[ok] * red[ok]) / sum(wt[ok]) else NA_real_,
            reduction_q25 = qs[1L], reduction_median = qs[2L], reduction_q75 = qs[3L],
            posterior_to_prior = if (vw > 0) sum(wt * qv) / vw else NA_real_,
            var_between = vb, var_within = vw, var_total = vb + vw,
            share_between = if (vb + vw > 0) vb / (vb + vw) else NA_real_,
            var_posterior_means = wvar(con$mean), mean_posterior_var = sum(wt * qv))
  structure(list(respondents = resp, summary = summ, diagnostics = dg,
                 settings = c(post$settings, list(contrast = stats::setNames(cc, ctx$feature_names),
                                                  weighted = !is.null(ww) && length(unique(wt)) > 1L))),
            class = "sc_learning")
}

#' @export
print.sc_learning <- function(x, digits = 3, ...) {
  s <- x$summary; f <- function(v) formatC(v, format = "f", digits = digits)
  cat(sprintf("Learning from choices: %d respondents%s, %s choices each on average\n", as.integer(s[["n"]]),
              if (isTRUE(x$settings$weighted)) " (weighted)" else "", formatC(s[["tasks"]], format = "f", digits = 1)))
  cat(sprintf("  variance reduction: mean %s, quartiles %s, %s, %s\n", f(s[["reduction_mean"]]),
              f(s[["reduction_q25"]]), f(s[["reduction_median"]]), f(s[["reduction_q75"]])))
  cat(sprintf("  mean posterior variance / prior variance: %s\n", f(s[["posterior_to_prior"]])))
  cat(sprintf("  variance of the contrast: %s between characteristics + %s within = %s (%s%% between)\n",
              f(s[["var_between"]]), f(s[["var_within"]]), f(s[["var_total"]]),
              formatC(100 * s[["share_between"]], format = "f", digits = 1)))
  cat(sprintf("  variance of posterior means %s + mean posterior variance %s = %s\n", f(s[["var_posterior_means"]]),
              f(s[["mean_posterior_var"]]), f(s[["var_posterior_means"]] + s[["mean_posterior_var"]])))
  invisible(x)
}
