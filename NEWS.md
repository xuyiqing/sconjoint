# sconjoint 0.6.0

Development version (0.5.0.9000). Three additions; the estimator and every existing result are
unchanged.

* `sc_fit(hidden = integer(0))` is now documented as the linear-mean model: with no hidden layer,
  mean tastes are an affine function of the respondent characteristics, which is the standard
  hierarchical (mixed) logit with covariates in the mean and normal tastes. It was already
  accepted; the same folds, taste factors, polish and downstream functions apply, so it can serve
  as a benchmark for the neural-network mean.
* New `sc_ideal()`: the distribution of respondents' most-preferred level of an attribute over the
  experiment's menu, for attributes that enter utility through several coded features (such as a
  linear and a squared term). It reports the share of respondents for whom each menu level is the
  best one, the shares at the lowest, an interior and the highest level, and the mean
  most-preferred level, overall or by group. New `sc_br_ideal()` builds the menu of one tax bracket
  in the Ballard-Rosa, Martin and Scheve (2017) application, with displayed revenue held fixed or
  following the revenue rule in expectation.
* New `sc_learning()`: for a taste contrast, how much each respondent's own choices add to what
  their characteristics predict. It returns each respondent's prior and posterior mean and standard
  deviation and the variance reduction, and a summary with the split of the contrast's variance
  into the part between respondents with different characteristics and the part among respondents
  with the same characteristics.
* `sc_ideal()`, `sc_br_ideal()` and `sc_learning()` are fitted descriptive summaries, like
  `sc_fitted_law()`: each respondent is evaluated at the fit of the fold that held them out, and
  there is no one-step correction, standard error or interval.

# sconjoint 0.5.0

This version reproduces the paper's current results (the December 2026 draft): the Graham and
Svolik application now follows their partisan-bias specification, and both applications choose the
number of taste factors inside each training fold.

* `sc_fit(q = )` takes several numbers of taste factors. In each fold it trains every candidate on
  the same training and validation respondents, keeps the one with the smallest validation loss
  (ties to fewer factors), and polishes and scores only that one. The held-out respondents play no
  part in the choice, so folds can end with different numbers. The fit's `selection` table lists
  every candidate's validation loss; `sc_states()`, `sc_estimate()`, `sc_save()` and `sc_load()`
  handle fits whose folds differ in `q`, and the table is kept in `$fits$selection`.
* New `sc_select_factors()`: combines separate fits at fixed numbers of factors by the same rule.
  `sc_select_rank()` still compares such fits by held-out log score.
* `gs2020` gains `scandal` and four columns of the partisan-bias model: `diff_violation`,
  `diff_copartisan_violation`, `diff_economic_rating_sq` and `diff_social_rating_sq`. New dataset
  `gs2020_ratings`: each respondent's ratings of the sixteen policy positions.
* `sc_example_data("gs_pooled")` builds the paper's current inputs (five features; 1,587
  respondents, 17,284 matchups without a scandal) and is now the default; `"gs"` keeps the earlier
  30-feature specification. New built-in design `"gs_pooled"`, which codes simulated matchups with
  each respondent's own ratings.
* `sc_contest()` and `sc_ame_rows()` take a list of contest matrices, one per respondent, for
  contests whose coded difference depends on the respondent (here, on their ratings).
* New saved fits `gs_pooled.rds` and `br_selected.rds` (GitHub release `fits-2026-12`), with which
  `sc_estimate()` reproduces the paper's estimates, standard errors and intervals. The book's
  application chapters use them.

* Fixed a stale read in the two optional on-disk information caches (`.rum_cond_info_fold()` and
  `.rum_model_info_fold()`; internal, off by default). Their keys covered the fold's fitted state
  but not the common parameters (`kappa`, the loadings, `omega`) passed with it. A call with no fold
  state and changed common parameters therefore read back the earlier matrix. The keys now include
  those parameters whenever the fold state does not already fix them. Keys of caches written with a
  fold state are unchanged. `sc_states()` and `sc_estimate()` do not use these caches, so no
  estimate changes. Found by Jens Hainmueller.

# sconjoint 0.4.3

* `sc_plot_laws()`, `sc_plot_estimates()` and `sc_plot_preferences()` take `groups`: rows that belong
  together (for example the levels of one attribute) are named in grey at the left, with a small gap
  between groups. In `sc_plot_laws(layout = "ridges")` and Panel B of `sc_plot_preferences()` the
  ridge fills alternate from group to group.
* `sc_plot_laws(layout = "ridges")` now also takes `means` (a vertical line from the baseline to the
  outline at each estimated mean) and draws each ridge only where it holds mass. New arguments
  `height` (about 1.3 lets each ridge rise over the row above it), `bins` and `outline = "line"`
  (a line through the bin midpoints instead of steps).
* New `sc_plot_shares()`: preference shares as favoring (blue, right) and opposing (red, left) bars
  with each share's 95% interval, optional `reference` values (such as the truth in a simulation),
  and `labels`, `order` and `groups` like the other plots.
* New `sc_compare()`: compares an estimate table with another model's estimates of the same
  targets (each difference with its standard error and 95% interval, paired through the
  respondents' influence values when both models were fitted to the same respondents), or with known
  true values in a simulation (error and coverage). Prints a summary line, gives a markdown table
  with `format = "markdown"`, and serves as `reference` for the plots.
* Estimate tables name the rows of their influence values by respondent id.
* New `sc_spread()`: each feature's spread of tastes among respondents with the same
  characteristics (the square roots of the diagonal of `Lambda Lambda'`), by fold and averaged.
* `sc_estimate()` gains `cores`: independent targets run in parallel forked processes with the same
  results as one process (one after another on Windows).
* Estimate tables print compactly: name, estimate, `plug_in`, SE, interval and n, rounded to
  `digits` decimal places, with a note on any update that did not converge; `print(x, all = TRUE)`
  shows every column.
* Ridge fills are opaque tints of the same colors, so overlapping ridges cover each other's tails;
  the zero line is drawn over them.
* The book's applications draw each attribute's fitted tastes as one grouped ridge figure on a
  shared axis; the plots chapter adds the share bars and examples of adjusting a figure (labels,
  order, colors, axis limits, several plots in one figure); and the prose was rewritten for
  readability. Estimates and numbers are unchanged.

# sconjoint 0.4.2

* Documentation only; the estimator and its results are unchanged.
* The paper's saved fits, `gs_q3.rds` and `br_q4.rds`, are published with the GitHub release
  `fits-2026-11`. The book gives their checksums, a download example and how they were made.
* The README example gives its three targets distinct names, as `sc_estimate()` requires.
* DESCRIPTION and the help for `sc_contest()` and `sc_br_plan_contest()` state the inference claims
  more narrowly: the contest target is expected support, not the probability of winning an election;
  importance is descriptive; posterior summaries condition on the fitted parameters.

# sconjoint 0.4.1

* The package now fits one model, the structural random-utility model of Acharya, Hainmueller and
  Xu (2026): a mixed logit for repeated choices whose mean tastes come from a neural network, with
  `q` taste factors.
* Workflow: `sc_design()`, `sc_code()`, `sc_data()`, `sc_example_data()`, `sc_fit()`,
  `sc_select_rank()`, `sc_states()`, `sc_save()`, `sc_load()`.
* Quantities: `sc_mean()`, `sc_share()`, `sc_contest()`, `sc_ame_switch()`, `sc_importance()`,
  `sc_decisiveness()` and others, estimated by `sc_estimate()` with a cross-fitted one-step
  correction; `sc_posterior()` for individual respondents.
* Plots and tables in base graphics: `sc_plot_estimates()`, `sc_plot_laws()`,
  `sc_plot_preferences()`, `sc_plot_importance()`, `sc_plot_lines()`, `sc_plot_posterior()`,
  `sc_table()`.
* Data: `gs2020` and `br2017` as used in the paper; `simconjoint`, a simulated experiment with a
  known truth.
* Removed: `scfit()`, `scmix()` and their functions, the datasets `sw2022`, `bs2013` and
  `simdata`, and the dependence on 'torch'.

# sconjoint 0.2.2

* Earlier estimator `scfit()` (a deep network trained with 'torch') with debiased quantities and
  five bundled datasets; fixes from the CRAN review of 0.2.1.
