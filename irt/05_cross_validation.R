#!/usr/bin/env Rscript
# =====================================================================
# One CV task = one fold x one model.
# Usage:  Rscript irt_cv_task.R <fold: 1-5> <model: uni|bf2|bf4>
#
# Needs (made once by your setup script, see notes):
#   output/cv_setup.rds  list(items, spec2, spec4, itype, folds, ids)
#   output/cv_dat.rds    the collapsed item data frame `dat` (saveRDS(dat, ...))
#
# Env vars:  THREADS=<n>  worker processes for mirtCluster (default 1)
#            SMOKE=1      tiny, fast run to test the pipeline (5 cycles, small sample)
# Writes:    model_output/cv_parts/fold<f>_<model>_row.rds   (result row)
#            model_output/cv_models/fold<f>_<model>_model.rds (fitted model)
# =====================================================================
suppressPackageStartupMessages(library(mirt))

# ---- config (keep in sync with your setup script) ----
SETUP_PATH <- "output/cv_setup.rds"
DAT_PATH   <- "output/cv_dat.rds"
PARTS_DIR  <- "model_output/cv_parts"
MODELS_DIR <- "model_output/cv_models"
SEED       <- 4
MASK_PROP  <- 0.30      # share of each held-out person's answers hidden for prediction
MIN_KEEP   <- 5         # held-out person needs >= this many unmasked answers
CYC_FULL   <- 500       # EM cycles 
TOL_FORCE  <- 0.0000001 # super small so 500 cycles always run
THREADS    <- as.integer(Sys.getenv("THREADS", "1"))
SMOKE      <- Sys.getenv("SMOKE", "0") == "1" # for smoke test
if (SMOKE) CYC_FULL <- 5

# ---- arguments ----
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 2) stop("Usage: Rscript irt_cv_task.R <fold 1-5> <model uni|bf2|bf4>")
f  <- as.integer(args[1])
nm <- args[2]
# TODO: adjust model names (ex: "uni", "bf2", "bf3", "bf4", "bf5")
stopifnot(!is.na(f), nm %in% c(<HERE>)) 

log_msg <- function(...) {
  cat(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "|", ..., "\n")
  flush.console()
}
dir.create(PARTS_DIR,  recursive = TRUE, showWarnings = FALSE)
dir.create(MODELS_DIR, recursive = TRUE, showWarnings = FALSE)
prefix <- if (SMOKE) "smoke_" else ""

# ---- load setup and data ----
setup <- readRDS(SETUP_PATH)
dat   <- readRDS(DAT_PATH)
itype <- setup$itype
folds <- setup$folds
# TODO: adjust model specs (ex: uni = NULL, bf2 = setup$spec2, bf3 = setup$spec3)
spec  <- switch(nm, uni = NULL, <HERE>) 

stopifnot(nrow(dat) == length(folds),
          identical(names(dat), setup$items),
          f %in% unique(folds))
if (!is.null(spec)) stopifnot(identical(names(dat), names(spec)))

tr <- dat[folds != f, , drop = FALSE]
te <- dat[folds == f, , drop = FALSE]

if (SMOKE) {
  set.seed(1)
  tr <- tr[sample(nrow(tr), min(3000, nrow(tr))), , drop = FALSE]
  te <- te[sample(nrow(te), min(1000, nrow(te))), , drop = FALSE]
}

# every training fold must contain every response category of every item
n_cat  <- sapply(dat, function(x) length(unique(na.omit(x))))
tr_cat <- sapply(tr,  function(x) length(unique(na.omit(x))))
if (any(tr_cat < n_cat)) {
  msg <- paste0("Fold ", f, ": categories missing in training for: ",
                paste(names(tr_cat)[tr_cat < n_cat], collapse = ", "))
  if (SMOKE) warning(msg) else stop(msg)
}

log_msg(sprintf("task fold=%d model=%s | train rows=%d test rows=%d threads=%d cycles=%d",
                f, nm, nrow(tr), nrow(te), THREADS, CYC_FULL))
if (THREADS > 1) mirtCluster(THREADS)

# ---- model helpers ----
# training fit: runs all CYC_FULL cycles (TOL is too small to trigger convergence)
fit_train <- function(d, spec) suppressWarnings(
  if (is.null(spec)) {
    mirt(d, 1, itemtype = itype, verbose = FALSE, TOL = TOL_FORCE,
         technical = list(NCYCLES = CYC_FULL))
  } else {
    bfactor(d, spec, itemtype = itype, verbose = FALSE, TOL = TOL_FORCE,
            technical = list(NCYCLES = CYC_FULL))
  }
)

# fixed-parameter model, used to get the held-out log-likelihood
fit_fixed <- function(d, spec, pars) {
  if (is.null(spec)) {
    mirt(d, 1, itemtype = itype, pars = pars, verbose = FALSE)
  } else {
    bfactor(d, spec, itemtype = itype, pars = pars, verbose = FALSE)
  }
}

# Marginal log-likelihood of held-out people with item parameters FIXED at the
# training values. NA if mirt cannot build the model (e.g. a category is absent).
heldout_loglik <- function(mod, test_dat, spec) {
  tryCatch({
    sv <- mod2values(mod)
    sv$est <- FALSE
    m <- fit_fixed(test_dat, spec, sv)
    as.numeric(extract.mirt(m, "logLik"))
  }, error = function(e) { log_msg("heldout_loglik failed:", conditionMessage(e)); NA_real_ })
}

# Hide MASK_PROP of each held-out person's answers, estimate their traits from
# the rest, predict the hidden ones.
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
  sc    <- fscores(mod, method = "EAP", response.pattern = as.data.frame(Xin),
                   QMC = nfact > 1)      # quasi-Monte Carlo only needed for multidimensional models
  # pick the trait columns by name, whatever the column layout of the output
  theta_cols <- setdiff(colnames(sc), c(colnames(Xin), grep("^SE_", colnames(sc), value = TRUE)))
  Theta <- as.matrix(sc[, theta_cols, drop = FALSE])
  stopifnot(ncol(Theta) == nfact, !anyNA(Theta))
  
  ll_sum <- 0; se_sum <- 0; n <- 0
  for (j in seq_len(J)) {
    rows <- which(M[, j])
    if (!length(rows)) next
    it <- extract.item(mod, j)
    P  <- probtrace(it, Theta[rows, , drop = FALSE])
    K  <- ncol(P)
    x  <- X[rows, j]
    if (any(x > K - 1)) next                                  # category unseen in training
    p_obs  <- pmax(P[cbind(seq_along(rows), x + 1)], 1e-10)
    exp_sc <- as.numeric(P %*% (0:(K - 1))) / (K - 1)         # expected score, 0-1 scale
    ll_sum <- ll_sum - sum(log(p_obs))
    se_sum <- se_sum + sum((exp_sc - x / (K - 1))^2)
    n      <- n + length(rows)
  }
  c(logloss = ll_sum / n, rmse = sqrt(se_sum / n), n_masked = n)
}

# ---- run ----
t0  <- Sys.time()
log_msg("fitting")
mod <- fit_train(tr, spec)
min_fit <- as.numeric(difftime(Sys.time(), t0, units = "mins"))
log_msg(sprintf("fit done in %.1f min | iterations: %s", min_fit, extract.mirt(mod, "iterations")))

# keep the fitted model right away so a later failure never loses the fit
saveRDS(mod, file.path(MODELS_DIR, sprintf("%sfold%d_%s_model.rds", prefix, f, nm)))

log_msg("held-out log-likelihood")
ll <- heldout_loglik(mod, te, spec)
log_msg("held-out log-likelihood:", ll)

log_msg("masked prediction")
me <- tryCatch(masked_error(mod, te, seed = SEED + f),
               error = function(e) {
                 log_msg("masked_error failed:", conditionMessage(e))
                 c(logloss = NA_real_, rmse = NA_real_, n_masked = NA_real_)
               })

row <- data.frame(
  fold = f, model = nm,
  converged = extract.mirt(mod, "converged"),     # FALSE is expected: TOL is set so all cycles run
  iterations = extract.mirt(mod, "iterations"),
  train_logLik = extract.mirt(mod, "logLik"),
  train_BIC = extract.mirt(mod, "BIC"),
  test_ll = ll,
  test_ll_per_person = ll / nrow(te),
  test_deviance_per_person = -2 * ll / nrow(te),
  masked_logloss = me[["logloss"]],
  masked_rmse = me[["rmse"]],
  n_masked = me[["n_masked"]],
  minutes_fit = min_fit,
  minutes_total = as.numeric(difftime(Sys.time(), t0, units = "mins"))
)
saveRDS(row, file.path(PARTS_DIR, sprintf("%sfold%d_%s_row.rds", prefix, f, nm)))
print(row)
log_msg("done")
