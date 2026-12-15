###############################################################################
# data-raw/make_br_selected_fit.R
#
# Pack the paper's v4 Ballard-Rosa fit (training-only factor selection:
# q = 5,5,4,4,2 by fold) into the compact saved fit br_selected.rds.
#
# Inputs (no refitting, no new information):
#   SCONJOINT_BR_Q4   the saved fixed-rank fit br_q4.rds (release fits-2026-11):
#                     folds 3 and 4, where training-only selection also chose q = 4;
#   SCONJOINT_BR_SEL  analysis/2026-12-06_rum_rank_selection/br_training_only/state:
#                     the selected states of folds 1, 2 (q = 5) and 5 (q = 2), with
#                     their conditional information parts;
#   SCONJOINT_BR_RUN  analysis/2026-11-14_rum_qfactor: the fold fits (networks,
#                     covariate scaling, held-out scores, validation respondents).
#
# Run from the package root, with the package installed from this tree:
#   SCONJOINT_BR_Q4=... SCONJOINT_BR_SEL=... SCONJOINT_BR_RUN=... SCONJOINT_FITS=<out> \
#     Rscript data-raw/make_br_selected_fit.R
###############################################################################
suppressMessages(library(sconjoint))
ns <- asNamespace("sconjoint"); f_ <- function(n) get(n, ns)
q4 <- sc_load(Sys.getenv("SCONJOINT_BR_Q4"))
sel_dir <- normalizePath(Sys.getenv("SCONJOINT_BR_SEL"), mustWork = TRUE)
run <- normalizePath(Sys.getenv("SCONJOINT_BR_RUN"), mustWork = TRUE)
out_dir <- Sys.getenv("SCONJOINT_FITS", "fits"); dir.create(out_dir, showWarnings = FALSE)
x <- q4$data; d <- x$data; IDS <- d$ids
stopifnot(identical(q4$q, 4L))
ranks <- c(`1` = 5L, `2` = 5L, `3` = 4L, `4` = 4L, `5` = 2L)
fit_file <- function(q, k) file.path(run, "results", if (q <= 3L) "s3/fits" else sprintf("s3b/fits_q%d", q),
                                     sprintf("fit_br_net_q%d_f%d.rds", q, k))
folds <- q4$folds; fits <- q4$fits$folds
for (k in c(1L, 2L, 5L)) {
  q <- ranks[[as.character(k)]]
  st <- readRDS(file.path(sel_dir, sprintf("br_training_q%d_f%d_n2048.rds", q, k)))
  ft <- readRDS(fit_file(q, k))
  stopifnot(st$q == q, st$k == k, identical(st$ids, IDS), identical(st$te, folds[[as.character(k)]]$te),
            identical(ft$te, st$te), max(abs(unname(ft$mu_all) - unname(st$mu))) == 0,
            st$quad_score$points == q4$score$points, st$quad_score$n_fac == q)
  te <- st$te
  mu <- st$mu; dimnames(mu) <- list(IDS, d$feature_names)
  folds[[as.character(k)]] <- list(k = k, te = te, mu = mu, th = st$th,
    output_score = unname(st$ev$output_score[te, , drop = FALSE]),
    common_score = unname(st$ev$common_score[te, , drop = FALSE]),
    parts = st$parts, diag = st$diag, sub = f_("rum_subset")(d, IDS[te]), fit_sha = st$fit_sha)
  net <- f_(".sc_network")(ft$post$network, length(ft$preprocess$columns), d$p, ft$hidden)
  mu_chk <- f_("rum_dnn_gaussian_forward")(net, f_(".rum_preprocess_apply")(ft$preprocess, x$Z, IDS))
  stopifnot(max(abs(unname(mu_chk) - unname(st$mu))) < 1e-12)
  fits[[as.character(k)]] <- list(k = k, network = net, preprocess = ft$preprocess, heldout = ft$heldout,
                                  validation = IDS[ft$val], loading = ft$post$loading)
  message(sprintf("fold %d: q = %d from the training-only selection run", k, q))
}
# The selection table: every candidate's saved inner-validation loss (taken before refit and polish).
selection <- do.call(rbind, lapply(1:5, function(k) do.call(rbind, lapply(1:5, function(q) {
  sl <- readRDS(fit_file(q, k))$selection
  data.frame(fold = k, q = q, n_validation = NA_integer_, validation_loss = sl$validation_loss,
             epoch = as.numeric(sl$epoch), selected = FALSE)
}))))
for (k in 1:5) {
  ii <- selection$fold == k
  selection$n_validation[ii] <- length(fits[[as.character(k)]]$validation)
  stopifnot(selection$q[ii][which.min(selection$validation_loss[ii])] == ranks[[k]])
  selection$selected[ii] <- selection$q[ii] == ranks[[k]]
}
settings <- q4$fits$settings; settings$candidates <- 1:5
s <- f_(".sc_new_states")(x, ranks, folds, q4$score, q4$info,
                          fits = list(folds = fits, settings = settings, selection = selection))
file <- file.path(out_dir, "br_selected.rds")
sc_save(s, file)
stopifnot(identical(sc_load(file)$q, s$q))
message("wrote ", file, " (", file.size(file), " bytes); md5 ", unname(tools::md5sum(file)))
