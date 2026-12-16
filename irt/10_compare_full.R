# =====================================================================
# 10_final_compare.R
# Scores the item-frequency and person-average baselines on the 20% TEST set, using
# exactly the same hidden responses as the final models (same seed, same mask),
# then joins them to the final models' results.
# Run locally after the final fits are done and 08_prep_test.R has been run.
# =====================================================================

sink("10_output.txt")

dat <- readRDS("output/cv_dat.rds")             # all training rows (the 80%)
tst <- readRDS("output/test_dat.rds")$dat       # the 20% test rows

# TODO: match setup with previous scripts
SEED_TEST <- 4; MASK_PROP <- 0.30; MIN_KEEP <- 5
stopifnot(identical(names(dat), names(tst)))

# ---- recreate the identical hidden responses ----
set.seed(SEED_TEST)
X   <- as.matrix(tst)
obs <- !is.na(X)
M   <- obs & matrix(runif(length(X)) < MASK_PROP, nrow(X), ncol(X))
Xin <- X; Xin[M] <- NA
ok  <- rowSums(!is.na(Xin)) >= MIN_KEEP & rowSums(M) > 0
X <- X[ok, , drop = FALSE]; Xin <- Xin[ok, , drop = FALSE]; M <- M[ok, , drop = FALSE]

Kj <- sapply(dat, function(x) max(x, na.rm = TRUE)) + 1L      # categories per item

# ---- baseline 1: item frequencies from the training data (no person information) ----
ll_sum <- 0; se_sum <- 0; n <- 0
for (j in seq_len(ncol(X))) {
  rows <- which(M[, j]); if (!length(rows)) next
  tab <- tabulate(dat[[j]] + 1L, nbins = Kj[j])
  p   <- (tab + 0.5) / sum(tab + 0.5)
  x   <- X[rows, j]
  ll_sum <- ll_sum - sum(log(p[x + 1]))
  exp_sc <- sum(p * (0:(Kj[j] - 1))) / (Kj[j] - 1)
  se_sum <- se_sum + sum((exp_sc - x / (Kj[j] - 1))^2)
  n <- n + length(rows)
}
base <- c(base_logloss = ll_sum / n, base_rmse = sqrt(se_sum / n), base_n = n)

# ---- baseline 2: item mean + person's average deviation on their visible answers ----
scale01 <- function(A) sweep(A, 2, Kj - 1, "/")
mu   <- sapply(seq_along(Kj), function(j) mean(dat[[j]], na.rm = TRUE) / (Kj[j] - 1))
d    <- rowMeans(sweep(scale01(Xin), 2, mu, "-"), na.rm = TRUE)
pred <- pmin(pmax(matrix(mu, nrow(X), ncol(X), byrow = TRUE) + d, 0), 1)
pbase_rmse <- sqrt(mean((pred[M] - scale01(X)[M])^2))

# ---- join to the final models ---- (need to edit to match models)
files <- list.files("model_output/final", pattern = "^(uni|bf2|bf3|bf4|bf5)_row\\.rds$", full.names = TRUE)
res   <- do.call(rbind, lapply(files, readRDS))

stopifnot(all(res$n_masked == base[["base_n"]]))     # same hidden responses as the models

out <- data.frame(
  model          = res$model,
  masked_logloss = res$masked_logloss,
  base_logloss   = base[["base_logloss"]],
  logloss_gain   = base[["base_logloss"]] - res$masked_logloss,
  masked_rmse    = res$masked_rmse,
  base_rmse      = base[["base_rmse"]],
  pbase_rmse     = pbase_rmse,
  rmse_gain_vs_item   = base[["base_rmse"]] - res$masked_rmse,
  rmse_gain_vs_person = pbase_rmse - res$masked_rmse,
  test_ll_per_person  = res$test_ll_per_person
)
out <- out[order(out$masked_logloss), ]
print(out, digits = 4)
write.csv(out, "model_output/final_test_comparison.csv", row.names = FALSE)

sink()
