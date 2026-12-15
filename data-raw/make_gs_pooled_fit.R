###############################################################################
# data-raw/make_gs_pooled_fit.R
#
# Pack the paper's v4 GS fit (Graham-Svolik partisan-bias specification,
# training-only factor selection: q = 3,4,4,4,4 by fold) into the compact saved
# fit gs_pooled.rds that the book's GS chapter loads with sc_load().
#
# Input: the selected-state checkpoints of the paper's run,
#   analysis/2026-12-14_gs_partisan_bias/actual_checkpoint.tar.gz
# (candidate_q*_f*.rds: every candidate's training; state_f*.rds: the selected
# fold states with their information parts), extracted to SCONJOINT_GSP_CKPT.
# Nothing is refitted and no information is recomputed: the fold states'
# fitted means, parameters, scores and weight parts are the run's own. The
# polish step (deterministic L-BFGS-B) is re-run only to recover each fold's
# network weights, which the checkpoints do not store. On another machine the
# polish is not bit-identical: the recovered networks reproduce the stored
# fitted means to about 2e-6 (fold 5; recorded per fold as diag$network_mu_error).
# The networks serve only predictions for new respondents; every estimate uses
# the stored fold states, which are the paper's.
#
# Run from the package root, with the package installed from this tree:
#   SCONJOINT_GSP_CKPT=<dir>/actual SCONJOINT_FITS=<out dir> Rscript data-raw/make_gs_pooled_fit.R
###############################################################################
suppressMessages(library(sconjoint))
ns <- asNamespace("sconjoint"); f_ <- function(n) get(n, ns)
ck <- normalizePath(Sys.getenv("SCONJOINT_GSP_CKPT"), mustWork = TRUE)
out_dir <- Sys.getenv("SCONJOINT_FITS", "fits"); dir.create(out_dir, showWarnings = FALSE)
x <- sc_example_data("gs_pooled"); d <- x$data; IDS <- d$ids
ctl <- f_(".sc_paper_control")()
quad <- function(q, nodes) f_(".sc_sobol")(q, nodes, 20261114L)

one_fold <- function(k) {
  st <- readRDS(file.path(ck, sprintf("state_f%d.rds", k))); q <- st$q
  cand <- lapply(1:4, function(qq) readRDS(file.path(ck, sprintf("candidate_q%d_f%d.rds", qq, k))))
  vl <- vapply(cand, function(f) f$selection$validation_loss, 0)
  stopifnot(identical(st$ids, IDS), which.min(vl) == q, cand[[q]]$q == q,
            identical(cand[[q]]$te, st$te), identical(sort(IDS[cand[[q]]$val]), sort(x$validation[[k]])))
  fit <- cand[[q]]; tr <- fit$tr; te <- fit$te
  stopifnot(identical(te, which(x$fold == k)))
  train <- f_("rum_subset")(d, IDS[tr]); Ztr <- f_(".rum_preprocess_apply")(fit$preprocess, x$Z, IDS[tr])
  pol <- f_(".rum_dnn_polish")(train, Ztr, fit$final, bias = TRUE, quadrature = quad(q, 2048L), control = ctl)
  mu <- f_("rum_dnn_gaussian_forward")(pol$final$network, f_(".rum_preprocess_apply")(fit$preprocess, x$Z, IDS))
  err <- max(abs(unname(mu) - unname(st$mu)))
  if (err > 1e-5) stop(sprintf("fold %d: the recovered network gives fitted means off by %.3g", k, err))
  dimnames(mu) <- list(IDS, d$feature_names)
  test <- f_("rum_subset")(d, IDS[te])
  held <- sapply(c(8192L, 2048L), function(nd)
    f_("rum_dnn_gaussian_evaluate")(test, unname(st$mu[te, , drop = FALSE]), st$th$kappa, st$th$loading,
                              st$th$omega, quad(q, nd))$loglik, simplify = FALSE)
  names(held) <- c("sobol8192", "sobol2048")
  fold <- list(k = k, te = te, mu = mu, th = st$th,
               output_score = unname(st$ev$output_score[te, , drop = FALSE]),
               common_score = unname(st$ev$common_score[te, , drop = FALSE]),
               parts = st$parts, diag = cbind(st$diag, network_mu_error = err), sub = test,
               fit_sha = "1f7567ae5eb38f4c60c223c9221f81b6e5e56590")
  ft <- list(k = k, network = pol$final$network, preprocess = fit$preprocess, heldout = held,
             validation = IDS[fit$val], loading = pol$final$loading)
  message(sprintf("fold %d: q = %d, fitted means reproduced to %.2g, held-out %.4f", k, q, err, mean(held$sobol8192)))
  sel <- data.frame(fold = k, q = 1:4, n_validation = length(fit$val), validation_loss = vl,
                    epoch = vapply(cand, function(f) as.numeric(f$selection$epoch), 0), selected = 1:4 == q)
  list(q = q, fold = fold, fit = ft, selection = sel)
}
R <- parallel::mclapply(1:5, one_fold, mc.cores = 5L, mc.preschedule = FALSE)
if (!all(vapply(R, is.list, TRUE))) { print(R); stop("a fold failed") }
qv <- stats::setNames(vapply(R, `[[`, 0L, "q"), 1:5)
folds <- stats::setNames(lapply(R, `[[`, "fold"), 1:5)
fits <- stats::setNames(lapply(R, `[[`, "fit"), 1:5)
st1 <- readRDS(file.path(ck, "state_f1.rds"))
settings <- list(hidden = c(32L, 32L, 16L), seeds = c(42L, 7L, 1609L), control = ctl, nodes = 2048L,
                 check_nodes = 4096L, heldout_nodes = 8192L, quad_seed = 20261114L, heldout_rule = "sobol8192",
                 candidates = 1:4)
s <- f_(".sc_new_states")(x, qv, folds, score = list(points = 2048L, seed = 20261114L),
                          info = list(method = "louis", M = 300L, ny = 4L, nodes = 2048L,
                                      seed = as.integer(st1$cond$seed), eig_floor = 1e-6, partial = FALSE),
                          fits = list(folds = fits, settings = settings,
                                      selection = do.call(rbind, lapply(R, `[[`, "selection"))))
file <- file.path(out_dir, "gs_pooled.rds")
sc_save(s, file)
s2 <- sc_load(file)
stopifnot(identical(s2$q, s$q))
message("wrote ", file, " (", file.size(file), " bytes); md5 ", unname(tools::md5sum(file)))
