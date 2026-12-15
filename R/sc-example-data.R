#' Model inputs for the paper's two applications
#'
#' Builds, from the bundled data, the exact inputs the paper's fits used for
#' the Graham and Svolik (2020) candidate conjoint (`"gs_pooled"`, the
#' paper's current model; `"gs"`, the earlier specification) or the
#' Ballard-Rosa, Martin and Scheve (2017) tax-plan conjoint (`"br"`): the
#' choices and attribute contrasts, the respondent covariates fed to the
#' network, the five cross-fitting folds, the respondents held out for early
#' stopping in each fold, and the subgroup variables the reported quantities
#' use.
#'
#' For `"gs"`, the left-displayed candidate comes first: `y = 1` means the
#' respondent chose the candidate shown on the left, and `d` is left minus
#' right. Matchups whose candidate 1 was shown on the right (`on_left == 0`
#' in [gs2020]) are flipped. The covariates are the 16 columns of the main
#' fit.
#'
#' `"gs_pooled"` follows Graham and Svolik's partisan-bias specification,
#' as the paper does: five features (`diff_respParty`, `diff_violation`,
#' `diff_copartisan_violation`, `diff_economic_rating_sq`,
#' `diff_social_rating_sq`; see [gs2020]), the 1,587 respondents who rated
#' all 16 policy positions, and their 17,284 matchups without a scandal (11
#' per respondent). Folds and validation respondents are those of `"gs"`
#' restricted to these respondents. The groups add the 16 ratings
#' ([gs2020_ratings]), which the design law `"gs_pooled"` needs to code
#' simulated matchups.
#'
#' `"gs"` is the earlier 30-feature specification (each democratic violation,
#' governance position, scandal and candidate trait coded separately; 1,605
#' respondents, 20,657 matchups).
#'
#' For `"br"`, Plan A comes first, and the sample is the 1,991 respondents
#' with an income answer (`valid_income` in [br2017]). Each plan is coded as
#' a linear and a quadratic term per bracket rate and four Helmert contrasts
#' for the five revenue labels (16 features). The covariates are raw codes:
#' age in years, sex, education dummies, white, the income code, and party
#' dummies.
#'
#' @param app `"gs_pooled"` (Graham and Svolik 2020, partisan-bias
#'   specification; the default), `"gs"` (the earlier specification) or
#'   `"br"` (Ballard-Rosa, Martin and Scheve 2017).
#'
#' @return An `sc_data` object (see [sc_data()]) ready for [sc_fit()] and
#'   [sc_states()]:
#' \describe{
#'   \item{data}{One record per respondent, with choices `y` and contrasts `d`.}
#'   \item{Z}{Respondent covariates, one row per respondent (row names are
#'     the respondent ids), as the paper passed them to the network (it
#'     centres and scales them on each fold's training respondents).}
#'   \item{fold}{Cross-fitting fold of each respondent (1 to 5).}
#'   \item{validation}{A list with one element per fold: the ids of the
#'     training respondents held out to choose the number of training epochs.}
#'   \item{groups}{A data frame, one row per respondent, with `pid7` (party
#'     ID; GS: -3 strong Democrat to 3 strong Republican, 0 pure independent;
#'     BR: 1 strong Democrat to 7 strong Republican, 4 independent, 8 not
#'     sure) and `party` (`"Dem"`, `"Ind"`, `"Rep"`; BR `"Ind"` includes the
#'     74 "not sure" respondents, while the paper's independents are
#'     `pid7 == 4`). GS adds `ideology` (`"lib"` 1-3, `"mod"` 4, `"con"`
#'     5-7) and `PL` (1 for partisans and leaners, 0 for pure independents).}
#'   \item{design}{`"gs_pooled"`, `"gs"` or `"br"`, the built-in design law
#'     used by [sc_states()].}
#' }
#'
#' @seealso [gs2020], [gs2020_ratings], [br2017].
#' @examples
#' ex <- sc_example_data("br")
#' ex
#' dim(ex$Z)
#' table(ex$fold)
#' @export
sc_example_data <- function(app = c("gs_pooled", "gs", "br")) {
  app <- match.arg(app)
  if (app == "gs_pooled") return(.sc_example_gs_pooled())
  splits <- .sc_paper_splits[[app]]
  out <- if (app == "gs") .sc_example_gs() else .sc_example_br()
  if (!identical(out$ids, splits$ids))
    stop("The bundled data do not match the paper's respondent list.")
  groups <- data.frame(pid7 = out$pid7, party = out$party, stringsAsFactors = FALSE)
  if (app == "gs") {
    groups$ideology <- out$ideology
    groups$PL <- out$PL
  }
  sc_data(data = out$data, Z = out$Z, groups = groups, fold = splits$fold,
          validation = lapply(splits$validation, function(pos) out$ids[pos]), design = app)
}

# The paper's v4 GS model (Graham and Svolik's partisan-bias specification): the 1,587 respondents with
# all 16 policy ratings, the 11 non-scandal tasks of each (17,284 choices), five features; the folds and
# validation respondents are those of "gs" restricted to these respondents.
.sc_example_gs_pooled <- function() {
  gs <- sconjoint::gs2020
  rt <- sconjoint::gs2020_ratings
  splits <- .sc_paper_splits[["gs"]]
  keep_ids <- rt$respondent[stats::complete.cases(rt[, .RUM_GSP_RATINGS])]
  p1 <- gs[gs$profile == 1L & gs$scandal == 0L & gs$respondent %in% keep_ids, , drop = FALSE]
  d <- as.matrix(p1[, .RUM_GSP_FEATURES])
  y <- as.numeric(p1$choice)
  flip <- p1$on_left == 0L
  d[flip, ] <- -d[flip, , drop = FALSE]
  y[flip] <- 1 - y[flip]
  ids <- unique(p1$respondent)
  if (anyNA(d) || !identical(ids, splits$ids[splits$ids %in% keep_ids]))
    stop("The bundled data do not match the paper's respondent list.")
  data <- rum_data(.sc_by_respondent(y, p1$respondent),
                   unname(.sc_by_respondent(d, p1$respondent)), ids = ids,
                   feature_names = .RUM_GSP_FEATURES,
                   metadata = list(
                     orientation = "y=1 selects the candidate displayed on the left; d = left minus right (gs2020 reoriented with on_left).",
                     application = "Graham-Svolik (gs2020), partisan-bias specification: respondents with all 16 policy ratings, scandal tasks dropped"))
  r1 <- p1[!duplicated(p1$respondent), , drop = FALSE]
  zc <- c("z_ideo", "z_pid7", "z_trump", "z_age", "z_educ", "z_hhi", "z_auth",
          "z_knowl", "z_female", "z_race_black", "z_race_asian", "z_race_other",
          "E_ideal", "I_ideal", "M_ideal", "T_ideal")
  Z <- as.matrix(r1[, zc])
  dimnames(Z) <- list(ids, zc)
  pid7 <- as.numeric(r1$pid7)
  groups <- data.frame(pid7 = pid7, party = ifelse(pid7 < 0, "Dem", ifelse(pid7 > 0, "Rep", "Ind")),
                       ideology = ifelse(r1$ideo7 <= 3, "lib", ifelse(r1$ideo7 >= 5, "con", "mod")),
                       PL = as.numeric(pid7 != 0), stringsAsFactors = FALSE)
  groups <- cbind(groups, rt[match(ids, rt$respondent), .RUM_GSP_RATINGS])
  rownames(groups) <- NULL
  pos <- match(ids, splits$ids)
  validation <- lapply(splits$validation, function(v) splits$ids[v][splits$ids[v] %in% ids])
  sc_data(data = data, Z = Z, groups = groups, fold = splits$fold[pos], validation = validation,
          design = "gs_pooled")
}

# Split task rows into one block per respondent, keeping row order.
.sc_by_respondent <- function(x, resp) {
  f <- factor(resp, levels = unique(resp))
  if (is.matrix(x)) lapply(split(seq_len(nrow(x)), f), function(i) x[i, , drop = FALSE])
  else unname(split(x, f))
}

.sc_example_gs <- function() {
  gs <- sconjoint::gs2020
  p1 <- gs[gs$profile == 1L, , drop = FALSE]
  feat <- setdiff(grep("^diff_", names(p1), value = TRUE), .RUM_GSP_FEATURES[-1L])   # the 30 contrasts of "gs"
  d <- as.matrix(p1[, feat])
  y <- as.numeric(p1$choice)
  flip <- p1$on_left == 0L
  d[flip, ] <- -d[flip, , drop = FALSE]
  y[flip] <- 1 - y[flip]
  ids <- unique(p1$respondent)
  data <- rum_data(.sc_by_respondent(y, p1$respondent),
                   unname(.sc_by_respondent(d, p1$respondent)), ids = ids,
                   feature_names = feat,
                   metadata = list(
                     orientation = "y=1 selects the candidate displayed on the left; d = left minus right (gs2020 reoriented with on_left).",
                     application = "Graham-Svolik (gs2020)"))
  r1 <- p1[!duplicated(p1$respondent), , drop = FALSE]
  zc <- c("z_ideo", "z_pid7", "z_trump", "z_age", "z_educ", "z_hhi", "z_auth",
          "z_knowl", "z_female", "z_race_black", "z_race_asian", "z_race_other",
          "E_ideal", "I_ideal", "M_ideal", "T_ideal")
  Z <- as.matrix(r1[, zc])
  dimnames(Z) <- list(ids, zc)
  pid7 <- as.numeric(r1$pid7)
  list(data = data, Z = Z, ids = ids, pid7 = pid7,
       party = ifelse(pid7 < 0, "Dem", ifelse(pid7 > 0, "Rep", "Ind")),
       ideology = ifelse(r1$ideo7 <= 3, "lib", ifelse(r1$ideo7 >= 5, "con", "mod")),
       PL = as.numeric(pid7 != 0), app = "gs")
}

.sc_example_br <- function() {
  br <- sconjoint::br2017
  br <- br[br$valid_income, , drop = FALSE]
  A <- br[br$profile == 1L, , drop = FALSE]
  B <- br[br$profile == 2L, , drop = FALSE]
  if (!identical(A$respondent, B$respondent) || !identical(A$task, B$task))
    stop("br2017 must hold Plan A and Plan B rows for every task.")
  rates <- c("rate_L10", "rate_10_35", "rate_35_85", "rate_85_175",
             "rate_175_375", "rate_375P")
  prof <- function(p) {
    out <- stats::setNames(as.data.frame(p[, rates]), paste0("r", 1:6))
    out$taxrev <- 3 - p$revenue_score
    out
  }
  d <- .rum_design_code_profiles(.rum_design_spec("br"), prof(A), prof(B))
  y <- as.numeric(A$choice)
  ids <- unique(A$respondent)
  data <- rum_data(.sc_by_respondent(y, A$respondent),
                   unname(.sc_by_respondent(d, A$respondent)), ids = ids,
                   feature_names = colnames(d),
                   metadata = list(
                     orientation = "y=1 selects Plan A (profile 1); d = Plan A minus Plan B.",
                     application = "Ballard-Rosa, Martin and Scheve (br2017), valid-income respondents"))
  r <- A[!duplicated(A$respondent), , drop = FALSE]
  dummies <- function(x, lv, nm) {
    m <- vapply(lv, function(k) as.numeric(x == k), numeric(length(x)))
    m <- matrix(m, nrow = length(x))
    colnames(m) <- paste0(nm, "_", lv)
    m
  }
  Z <- cbind(age = r$resp_age, female = r$female, dummies(r$resp_educ, 2:6, "educ"),
             race_white = r$race_white, income = r$resp_income,
             dummies(r$resp_pid7, 2:8, "pid7"))
  rownames(Z) <- ids
  pid7 <- as.numeric(r$resp_pid7)
  list(data = data, Z = Z, ids = ids, pid7 = pid7,
       party = ifelse(pid7 <= 3, "Dem", ifelse(pid7 %in% 5:7, "Rep", "Ind")),
       ideology = NULL, PL = NULL, app = "br")
}
