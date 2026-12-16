# 07_compute_baseline.R
# Baseline: predict each hidden response from how common each answer is for that
# item in the training folds (no information about the person).

sink("07_output.txt")

.libPaths(c("/home/username/R/x86_64-pc-linux-gnu-library/4.5", .libPaths()))
options(mc.cores = as.integer(Sys.getenv("SLURM_CPUS_PER_TASK", "1")))


setup <- readRDS("output/cv_setup.rds")
dat   <- readRDS("output/cv_dat.rds")
folds <- setup$folds

# TODO: make sure this all matches with previous scripts
SEED <- 4; MASK_PROP <- 0.30; MIN_KEEP <- 5; K_FOLDS <- 5

baseline_fold <- function(f) {
  tr <- dat[folds != f, , drop = FALSE]
  te <- dat[folds == f, , drop = FALSE]

  # recreate EXACTLY the hidden responses the models were scored on
  set.seed(SEED + f)
  X   <- as.matrix(te)
  obs <- !is.na(X)
  M   <- obs & matrix(runif(length(X)) < MASK_PROP, nrow(X), ncol(X))
  Xin <- X; Xin[M] <- NA
  ok  <- rowSums(!is.na(Xin)) >= MIN_KEEP & rowSums(M) > 0
  X <- X[ok, , drop = FALSE]; M <- M[ok, , drop = FALSE]

  ll_sum <- 0; se_sum <- 0; n <- 0
  for (j in seq_len(ncol(X))) {
    rows <- which(M[, j])
    if (!length(rows)) next
    K   <- max(dat[[j]], na.rm = TRUE) + 1L                  # number of categories
    tab <- tabulate(tr[[j]] + 1L, nbins = K)                 # category counts, training folds only
    p   <- (tab + 0.5) / sum(tab + 0.5)                      # small smoothing, no zero probabilities
    x   <- X[rows, j]
    ll_sum <- ll_sum - sum(log(p[x + 1]))
    exp_sc <- sum(p * (0:(K - 1))) / (K - 1)                 # same 0-1 scale as the models
    se_sum <- se_sum + sum((exp_sc - x / (K - 1))^2)
    n      <- n + length(rows)
  }
  c(logloss = ll_sum / n, rmse = sqrt(se_sum / n), n_masked = n)
}

base <- data.frame(fold = 1:K_FOLDS, t(sapply(1:K_FOLDS, baseline_fold)))
names(base)[2:4] <- c("base_logloss", "base_rmse", "base_n")

res <- readRDS("model_output/cv_results.rds")
cmp <- merge(res[, c("fold", "model", "masked_logloss", "masked_rmse", "n_masked")], base, by = "fold")

# sanity check: the baseline must be scored on the same responses as the models
stopifnot(all(cmp$n_masked == cmp$base_n))

cmp$logloss_gain <- cmp$base_logloss - cmp$masked_logloss    # positive = model beats baseline
cmp$rmse_gain    <- cmp$base_rmse    - cmp$masked_rmse
print(cmp[order(cmp$model, cmp$fold), ], digits = 4)

summ <- aggregate(cbind(masked_logloss, base_logloss, logloss_gain,
                        masked_rmse, base_rmse, rmse_gain) ~ model, data = cmp, FUN = mean)
print(summ, digits = 4)
cat("Baseline log-loss, mean (SD) across folds:",
    round(mean(base$base_logloss), 4), "(", round(sd(base$base_logloss), 4), ")\n")


# ---- Person-level baseline: item mean + person offset ----
# prediction for hidden answer = item's training mean + person's average deviation
# from the item means on their VISIBLE answers (all on the 0-1 scale)

Kj <- sapply(dat, function(x) max(x, na.rm = TRUE)) + 1L      # categories per item

person_baseline_fold <- function(f) {
  tr <- dat[folds != f, , drop = FALSE]
  te <- dat[folds == f, , drop = FALSE]

  # same mask as before
  set.seed(SEED + f)
  X   <- as.matrix(te)
  obs <- !is.na(X)
  M   <- obs & matrix(runif(length(X)) < MASK_PROP, nrow(X), ncol(X))
  Xin <- X; Xin[M] <- NA
  ok  <- rowSums(!is.na(Xin)) >= MIN_KEEP & rowSums(M) > 0
  X <- X[ok, , drop = FALSE]; Xin <- Xin[ok, , drop = FALSE]; M <- M[ok, , drop = FALSE]

  # put everything on a 0-1 scale
  scale01 <- function(A) sweep(A, 2, Kj - 1, "/")
  Xn   <- scale01(X)
  Xinn <- scale01(Xin)

  # item means from the training folds
  mu <- sapply(seq_along(Kj), function(j) mean(tr[[j]], na.rm = TRUE) / (Kj[j] - 1))

  # person offset: average gap between their visible answers and the item means
  d <- rowMeans(sweep(Xinn, 2, mu, "-"), na.rm = TRUE)

  pred <- matrix(mu, nrow(X), ncol(X), byrow = TRUE) + d      # item mean + person offset
  pred <- pmin(pmax(pred, 0), 1)                              # keep within the 0-1 range

  se <- (pred[M] - Xn[M])^2
  c(rmse = sqrt(mean(se)), n_masked = sum(M))
}

pbase <- data.frame(fold = 1:K_FOLDS, t(sapply(1:K_FOLDS, person_baseline_fold)))
names(pbase)[2:3] <- c("pbase_rmse", "pbase_n")

cmp2 <- merge(cmp, pbase, by = "fold")
stopifnot(all(cmp2$n_masked == cmp2$pbase_n))     # same hidden responses again

cmp2$rmse_gain_vs_person <- cmp2$pbase_rmse - cmp2$masked_rmse   # positive = model beats person baseline

summ2 <- aggregate(cbind(masked_rmse, base_rmse, pbase_rmse, rmse_gain_vs_person) ~ model,
                   data = cmp2, FUN = mean)
print(summ2, digits = 4)

print(cmp2[order(cmp2$model, cmp2$fold), c("fold", "model", "rmse_gain_vs_person")])

sink()
