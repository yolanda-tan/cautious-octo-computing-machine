#!/usr/bin/env Rscript
# =====================================================================
# Fit ONE model on all the training data (the 80%), then score it on the test set (the 20%).
# Usage:  Rscript irt_final_task.R <model: uni|bf2|bf4>
# Needs:  output/cv_setup.rds, output/cv_dat.rds, output/test_dat.rds (from 08_prep_test.R)
# Env:    THREADS=<n> workers for mirtCluster (default 1);  SMOKE=1 for a tiny test run
# Writes: model_output/final/<model>_model.rds, model_output/final/<model>_row.rds
# =====================================================================
suppressPackageStartupMessages(library(mirt))

SETUP_PATH <- "output/cv_setup.rds"
DAT_PATH   <- "output/cv_dat.rds"
TEST_PATH  <- "output/test_dat.rds"
OUT_DIR    <- "model_output/final"
SEED_TEST  <- 4          # same hidden responses for every model (09_final_compare.R uses this too)
MASK_PROP  <- 0.30
MIN_KEEP   <- 5
CYC_FULL   <- 500        # same as the CV runs; TOL_FORCE makes sure all cycles run
TOL_FORCE  <- 1e-10
THREADS    <- as.integer(Sys.getenv("THREADS", "1"))
SMOKE      <- Sys.getenv("SMOKE", "0") == "1"
if (SMOKE) CYC_FULL <- 5

args <- commandArgs(trailingOnly = TRUE)
# TODO: update model names (ex: uni|bf2)
if (length(args) != 1) stop("Usage: Rscript irt_final_task.R <model <HERE>>")
nm <- args[1]
# TODO: update model names (ex: "uni", "bf2")
stopifnot(nm %in% c(<HERE>))

log_msg <- function(...) { cat(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "|", ..., "\n"); flush.console() }
dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)
prefix <- if (SMOKE) "smoke_" else ""

# ---- load ----
setup <- readRDS(SETUP_PATH)
dat   <- readRDS(DAT_PATH)                 # ALL training rows (the 80%)
tst   <- readRDS(TEST_PATH)$dat            # the 20% test rows, coded with the training mapping
itype <- setup$itype
# TODO: update spec (ex: uni = NULL, bf2 = setup$spec2)
spec  <- switch(nm, bf<N FACTORS> = setup$spec<N FACTORS>)

stopifnot(identical(names(dat), setup$items), identical(names(tst), setup$items))
if (!is.null(spec)) stopifnot(identical(names(dat), names(spec)))

if (SMOKE) {
  set.seed(1)
  dat <- dat[sample(nrow(dat), 3000), , drop = FALSE]
  tst <- tst[sample(nrow(tst), 1000), , drop = FALSE]
}
log_msg(sprintf("model=%s | train rows=%d test rows=%d threads=%d cycles=%d",
                nm, nrow(dat), nrow(tst), THREADS, CYC_FULL))
if (THREADS > 1) mirtCluster(THREADS)

# ---- helpers (same as irt_cv_task.R) ----
fit_train <- function(d, spec) suppressWarnings(
  if (is.null(spec)) {
    mirt(d, 1, itemtype = itype, verbose = FALSE, TOL = TOL_FORCE, technical = list(NCYCLES = CYC_FULL))
  } else {
    bfactor(d, spec, itemtype = itype, verbose = FALSE, TOL = TOL_FORCE, technical = list(NCYCLES = CYC_FULL))
  }
)
fit_fixed <- function(d, spec, pars) {
  if (is.null(spec)) mirt(d, 1, itemtype = itype, pars = pars, verbose = FALSE)
  else bfactor(d, spec, itemtype = itype, pars = pars, verbose = FALSE)
}
# Held-out log-likelihood with item parameters frozen at the training values.
# mirt needs every item to show the same number of categories in the test data as in
# training, so items with a category missing from the test set are left out of THIS
# number (the same items for every model, so models stay comparable with each other).
# The result carries attribute "n_items" = how many items it covers.
heldout_loglik <- function(mod, test_dat, spec, train_dat) {
  tryCatch({
    n_tr <- sapply(train_dat, function(x) length(unique(na.omit(x))))
    n_te <- sapply(test_dat,  function(x) length(unique(na.omit(x))))
    bad  <- names(n_tr)[n_tr != n_te]
    keep <- setdiff(names(test_dat), bad)
    if (length(bad)) log_msg("held-out LL: leaving out", length(bad),
                             "items with a category missing in the test set:", paste(bad, collapse = ", "))
    if (length(keep) < 10) stop("fewer than 10 items with matching categories")

    td <- test_dat[, keep, drop = FALSE]
    it <- itype[keep]
    sp <- if (is.null(spec)) NULL else spec[keep]
    if (!is.null(sp)) stopifnot(setequal(unique(na.omit(sp)), unique(na.omit(spec))))  # no specific factor lost

    # parameter table for the REDUCED model, filled with the trained values (matched by item + name)
    sv_old <- mod2values(mod)
    sv_new <- if (is.null(sp)) mirt(td, 1, itemtype = it, pars = "values")
              else bfactor(td, sp, itemtype = it, pars = "values")
    idx <- match(paste(sv_new$item, sv_new$name), paste(sv_old$item, sv_old$name))
    stopifnot(!anyNA(idx))
    sv_new$value <- sv_old$value[idx]
    sv_new$est   <- FALSE

    m <- if (is.null(sp)) mirt(td, 1, itemtype = it, pars = sv_new, verbose = FALSE)
         else bfactor(td, sp, itemtype = it, pars = sv_new, verbose = FALSE)
    structure(as.numeric(extract.mirt(m, "logLik")), n_items = length(keep))
  }, error = function(e) { log_msg("heldout_loglik failed:", conditionMessage(e)); NA_real_ })
}
masked_error <- function(mod, test_dat, seed) {
  set.seed(seed)
  X    <- as.matrix(test_dat)
  obs  <- !is.na(X)
  M    <- obs & matrix(runif(length(X)) < MASK_PROP, nrow(X), ncol(X))
  Xin  <- X; Xin[M] <- NA
  ok   <- rowSums(!is.na(Xin)) >= MIN_KEEP & rowSums(M) > 0
  X <- X[ok, , drop = FALSE]; Xin <- Xin[ok, , drop = FALSE]; M <- M[ok, , drop = FALSE]
  J     <- ncol(X)
  nfact <- extract.mirt(mod, "nfact")
  sc    <- fscores(mod, method = "EAP", response.pattern = as.data.frame(Xin), QMC = nfact > 1)
  theta_cols <- setdiff(colnames(sc), c(colnames(Xin), grep("^SE_", colnames(sc), value = TRUE)))
  Theta <- as.matrix(sc[, theta_cols, drop = FALSE])
  stopifnot(ncol(Theta) == nfact, !anyNA(Theta))
  ll_sum <- 0; se_sum <- 0; n <- 0
  for (j in seq_len(J)) {
    rows <- which(M[, j]); if (!length(rows)) next
    P  <- probtrace(extract.item(mod, j), Theta[rows, , drop = FALSE])
    K  <- ncol(P); x <- X[rows, j]
    if (any(x > K - 1)) next
    p_obs  <- pmax(P[cbind(seq_along(rows), x + 1)], 1e-10)
    exp_sc <- as.numeric(P %*% (0:(K - 1))) / (K - 1)
    ll_sum <- ll_sum - sum(log(p_obs))
    se_sum <- se_sum + sum((exp_sc - x / (K - 1))^2)
    n      <- n + length(rows)
  }
  c(logloss = ll_sum / n, rmse = sqrt(se_sum / n), n_masked = n)
}

# ---- fit on all training data ----
t0 <- Sys.time()
log_msg("fitting")
mod <- fit_train(dat, spec)
min_fit <- as.numeric(difftime(Sys.time(), t0, units = "mins"))
log_msg(sprintf("fit done in %.1f min | iterations: %s", min_fit, extract.mirt(mod, "iterations")))
saveRDS(mod, file.path(OUT_DIR, sprintf("%s%s_model.rds", prefix, nm)))   # saved before scoring

# ---- score on the test set ----
log_msg("held-out log-likelihood")
ll <- heldout_loglik(mod, tst, spec, dat)
ll_items <- if (is.null(attr(ll, "n_items"))) NA_integer_ else attr(ll, "n_items")
ll <- as.numeric(ll)
log_msg("held-out log-likelihood:", ll, "| items covered:", ll_items, "of", ncol(tst))
log_msg("masked prediction")
me <- tryCatch(masked_error(mod, tst, seed = SEED_TEST),
               error = function(e) { log_msg("masked_error failed:", conditionMessage(e))
                                     c(logloss = NA_real_, rmse = NA_real_, n_masked = NA_real_) })

row <- data.frame(
  model = nm, n_train = nrow(dat), n_test = nrow(tst),
  converged = extract.mirt(mod, "converged"),       # FALSE is expected (TOL forces all cycles)
  iterations = extract.mirt(mod, "iterations"),
  train_logLik = extract.mirt(mod, "logLik"), train_BIC = extract.mirt(mod, "BIC"),
  test_ll = ll, test_ll_per_person = ll / nrow(tst), ll_n_items = ll_items,
  masked_logloss = me[["logloss"]], masked_rmse = me[["rmse"]], n_masked = me[["n_masked"]],
  minutes_fit = min_fit, minutes_total = as.numeric(difftime(Sys.time(), t0, units = "mins"))
)
saveRDS(row, file.path(OUT_DIR, sprintf("%s%s_row.rds", prefix, nm)))
print(row)
log_msg("done")
