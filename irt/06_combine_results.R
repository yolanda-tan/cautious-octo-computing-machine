# Combine the per-task result rows into the final CV table and summary.
# Run after all tasks have finished

sink("06_output.txt")

.libPaths(c("/home/username/R/x86_64-pc-linux-gnu-library/4.5", .libPaths()))
options(mc.cores = as.integer(Sys.getenv("SLURM_CPUS_PER_TASK", "1")))

PARTS_DIR <- "model_output/cv_parts"
# TODO: adjust folds and models (ex: "uni", "bf2")
K_FOLDS   <- <FOLDS>
MODELS    <- c(<MODELS>)

files <- list.files(PARTS_DIR, pattern = "^fold[0-9]+_[a-z0-9]+_row\\.rds$", full.names = TRUE)
res_df <- do.call(rbind, lapply(files, readRDS))
res_df <- res_df[order(res_df$model, res_df$fold), ]

# which of the 15 fold x model results are missing?
expected <- expand.grid(fold = seq_len(K_FOLDS), model = MODELS, stringsAsFactors = FALSE)
have     <- paste(res_df$fold, res_df$model)
missing  <- expected[!paste(expected$fold, expected$model) %in% have, ]
if (nrow(missing)) {
  cat("Missing results:\n"); print(missing)
} else {
  cat("All", nrow(expected), "fold x model results found.\n")
}

write.csv(res_df, "model_output/cv_results.csv", row.names = FALSE)
saveRDS(res_df, "model_output/cv_results.rds")

# ---- summary: mean and SD across folds ----
metrics <- c("test_ll_per_person", "masked_logloss", "masked_rmse")
summ <- do.call(rbind, lapply(split(res_df, res_df$model), function(d) {
  data.frame(model = d$model[1],
             folds_ok = sum(!is.na(d$masked_logloss)),
             as.list(sapply(setNames(metrics, metrics), function(m) mean(d[[m]], na.rm = TRUE))),
             as.list(sapply(setNames(metrics, paste0(metrics, "_sd")), function(m) sd(d[[m]], na.rm = TRUE))),
             check.names = FALSE)
}))
rownames(summ) <- NULL
write.csv(summ, "model_output/cv_summary.csv", row.names = FALSE)

cat("\n=== Per-fold results ===\n")
print(res_df[, c("fold", "model", "iterations", "test_ll_per_person",
                 "masked_logloss", "masked_rmse", "minutes_total")], digits = 4)
cat("\n=== Mean (SD) across folds ===\n")
print(summ, digits = 4)
cat("\nHigher test_ll_per_person is better; LOWER masked_logloss and masked_rmse are better.\n")

# ---- paired differences vs the unidimensional model, fold by fold ----
wide <- reshape(
  res_df[, c("fold", "model", "masked_logloss")],
  idvar = "fold",
  timevar = "model",
  direction = "wide"
)

need <- paste0("masked_logloss.", MODELS)

if (all(need %in% names(wide))) {
  other_models <- setdiff(MODELS, "uni")
  diff_cols <- character(0)

  for (m in other_models) {
    diff_name <- paste0(m, "_minus_uni")
    wide[[diff_name]] <- wide[[paste0("masked_logloss.", m)]] - wide[["masked_logloss.uni"]]
    diff_cols <- c(diff_cols, diff_name)
  }

  cat("\nPaired masked log-loss differences (negative = comparison model better):\n")
  print(wide[, c("fold", diff_cols), drop = FALSE], digits = 4)
} else {
  missing_cols <- setdiff(need, names(wide))
  warning("Missing expected reshaped columns: ", paste(missing_cols, collapse = ", "))
}

# ---- paired test-LL gaps, fold by fold (HIGHER LL is better, so POSITIVE = first model better) ----
wide_ll <- reshape(
  res_df[, c("fold", "model", "test_ll_per_person")],
  idvar = "fold",
  timevar = "model",
  direction = "wide"
)

need_ll <- paste0("test_ll_per_person.", MODELS)

if (all(need_ll %in% names(wide_ll))) {
  n_mod <- length(MODELS)
  vs_cols <- character(0)

  for (i in seq_len(n_mod - 1L)) {
    for (j in (i + 1L):n_mod) {
      m_first <- MODELS[j]
      m_second <- MODELS[i]
      col_name <- paste0(m_first, "_vs_", m_second)

      wide_ll[[col_name]] <-
        wide_ll[[paste0("test_ll_per_person.", m_first)]] -
        wide_ll[[paste0("test_ll_per_person.", m_second)]]

      vs_cols <- c(vs_cols, col_name)
    }
  }

  cat("\nPaired test-LL gaps per person (positive = first model better):\n")
  print(wide_ll[, c("fold", vs_cols), drop = FALSE], digits = 4)

  cat("\nSame gaps as 'times higher probability' (exp of the gap):\n")
  ratio_df <- cbind(
    fold = wide_ll$fold,
    as.data.frame(exp(as.matrix(wide_ll[, vs_cols, drop = FALSE])))
  )
  print(ratio_df, digits = 4)
} else {
  missing_ll <- setdiff(need_ll, names(wide_ll))
  warning("Missing expected reshaped columns: ", paste(missing_ll, collapse = ", "))
}

# ---- paired summary: is the average gap big relative to how much the gap wobbles? ----
paired_summary <- function(res_df, metric, a, b, lower_is_better = TRUE) {
  da <- res_df[res_df$model == a, c("fold", metric)]
  db <- res_df[res_df$model == b, c("fold", metric)]
  m  <- merge(da, db, by = "fold", suffixes = c("_a", "_b"))
  d  <- m[[paste0(metric, "_a")]] - m[[paste0(metric, "_b")]]
  d  <- d[!is.na(d)]
  data.frame(metric = metric,
             comparison = paste(a, "-", b),
             n_folds = length(d),
             mean_diff = mean(d),
             sd_diff = sd(d),
             mean_over_sd = abs(mean(d)) / sd(d),
             folds_favouring_first = if (lower_is_better) sum(d < 0) else sum(d > 0))
}

n_mod <- length(MODELS)
comparisons <- list()

if (n_mod >= 2L) {
  for (i in seq_len(n_mod - 1L)) {
    for (j in (i + 1L):n_mod) {
      comparisons[[length(comparisons) + 1L]] <- c(MODELS[j], MODELS[i])
    }
  }
}
metric_info <- list(masked_logloss = TRUE, masked_rmse = TRUE, test_ll_per_person = FALSE)

paired_tab <- do.call(rbind, lapply(names(metric_info), function(m) {
  do.call(rbind, lapply(comparisons, function(cc)
    paired_summary(res_df, m, cc[1], cc[2], lower_is_better = metric_info[[m]])))
}))
rownames(paired_tab) <- NULL

cat("\n=== Paired differences: mean, SD of the gap, and how many folds favour the first model ===\n")
print(paired_tab, digits = 4)
write.csv(paired_tab, "model_output/cv_paired_summary.csv", row.names = FALSE)

# ---- do the models share fold difficulty? (this is why raw SDs overstate the noise) ----
if (all(need %in% names(wide))) {
  cat("\nCorrelation of masked log loss across folds (close to 1 = same folds are hard for every model):\n")
  print(round(cor(wide[, need]), 3))
}

sink()
