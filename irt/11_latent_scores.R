# =====================================================================
# 10_latent_scores.R
# Latent cognitive scores (EAP) for every training AND test row, from the final models.
# Output: model_output/final/latent_scores.csv   (one row per visit)
#
# Usage:  Rscript 10_latent_scores.R            # all models
#         Rscript 10_latent_scores.R bf4        # just one model (scores are cached per model,
#                                               # the CSV is rebuilt from whatever has been scored)
# Env:    THREADS=<n> workers for mirtCluster (default 1)
#
# Needs: output/cv_setup.rds, output/cv_dat.rds, output/test_dat.rds,
#        output/data_binned.rds, output/split.rds, model_output/final/<model>_model.rds
# =====================================================================
suppressPackageStartupMessages({ library(mirt); library(dplyr) })

OUT_DIR     <- "model_output/final"
# TODO: change model list (ex: "uni", "bf2")
ALL_MODELS  <- c(<HERE>)
# TODO: change visit columns, as strings (ex: visit number, visit date)
VISIT_COLS  <- c(<HERE>)   # kept in the CSV if they exist in data_binned
CHUNK       <- 20000                        # rows scored at a time
OVERWRITE   <- FALSE                        # TRUE = re-score even if a cached scores file exists
THREADS     <- as.integer(Sys.getenv("THREADS", "1"))
# TODO: subject id column name
id <- "<SUBJECT ID>"

args   <- commandArgs(trailingOnly = TRUE)
MODELS <- if (length(args)) args else ALL_MODELS
stopifnot(all(MODELS %in% ALL_MODELS))
if (THREADS > 1) mirtCluster(THREADS)

log_msg <- function(...) { cat(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "|", ..., "\n"); flush.console() }

# ---- data and row identifiers (training rows first, then test rows) ----
setup <- readRDS("output/cv_setup.rds")
dat   <- readRDS("output/cv_dat.rds")                 # training items, same row order as setup$ids
test  <- readRDS("output/test_dat.rds")               # list(dat, ids)
tst   <- test$dat
stopifnot(identical(names(dat), names(tst)))

data_binned <- readRDS("output/data_binned.rds")
split_obj   <- readRDS("output/split.rds")
split_all   <- split_obj$train_people                 # id, group_strat, set, fold
vp          <- split_obj$verify_people
test_ids    <- unique(if (is.data.frame(vp)) vp[[id]] else vp)
visit_cols  <- intersect(VISIT_COLS, names(data_binned))

# same filters and merge as 08_prep_test.R, so the rows line up with dat / tst
train_meta <- data_binned %>%
  filter(.data[[id]] %in% split_all[[id]][split_all$set == "train"]) %>%
  select(any_of(c(id, visit_cols))) %>% as.data.frame()
train_meta <- merge(train_meta, split_all[, c(id, "fold")], by = id)
train_meta$set <- "train"
stopifnot(nrow(train_meta) == nrow(dat), identical(train_meta[[id]], setup$ids))

test_meta <- data_binned %>%
  filter(.data[[id]] %in% test_ids) %>%
  select(any_of(c(id, visit_cols))) %>% as.data.frame()
test_meta$fold <- NA_integer_
test_meta$set  <- "test"
stopifnot(nrow(test_meta) == nrow(tst), identical(test_meta[[id]], test$ids))

keep_cols <- c(id, visit_cols, "set", "fold")
meta    <- rbind(train_meta[, keep_cols], test_meta[, keep_cols])
all_dat <- rbind(dat, tst)
meta$n_answered <- rowSums(!is.na(all_dat))           # number of items each row answered
log_msg("rows to score:", nrow(all_dat), "| train:", nrow(dat), "| test:", nrow(tst))

# ---- scoring ----
score_rows <- function(mod, d) {
  nfact <- extract.mirt(mod, "nfact")
  idx   <- split(seq_len(nrow(d)), ceiling(seq_len(nrow(d)) / CHUNK))
  parts <- lapply(seq_along(idx), function(k) {
    i  <- idx[[k]]
    sc <- fscores(mod, method = "EAP", response.pattern = d[i, , drop = FALSE], QMC = nfact > 1)
    se_cols <- grep("^SE_", colnames(sc), value = TRUE)
    th_cols <- setdiff(colnames(sc), c(colnames(d), se_cols))
    stopifnot(length(th_cols) == nfact, length(se_cols) == nfact, nrow(sc) == length(i))
    log_msg(sprintf("  scored chunk %d/%d", k, length(idx)))
    out <- as.data.frame(sc[, c(th_cols, se_cols), drop = FALSE])
    names(out) <- c(th_cols, paste0(sub("^SE_", "", se_cols), "_se"))
    out
  })
  do.call(rbind, parts)
}

for (nm in MODELS) {
  f <- file.path(OUT_DIR, sprintf("scores_%s.rds", nm))
  if (file.exists(f) && !OVERWRITE) { log_msg(nm, ": cached scores found, skipping"); next }
  mf <- file.path(OUT_DIR, sprintf("%s_model.rds", nm))
  if (!file.exists(mf)) { log_msg(nm, ": model file not found, skipping"); next }
  log_msg("scoring with", nm)
  mod <- readRDS(mf)
  sc  <- score_rows(mod, all_dat)

  # name the columns: uni -> theta; bifactor -> general first, then S1..Sk
  th <- setdiff(names(sc), grep("_se$", names(sc), value = TRUE))
  se <- paste0(th, "_se")
  new_th <- if (nm == "uni") "theta" else c("general", paste0("S", seq_len(length(th) - 1)))
  names(sc)[match(th, names(sc))] <- paste0(nm, "_", new_th)
  names(sc)[match(se, names(sc))] <- paste0(nm, "_", new_th, "_se")
  saveRDS(sc, f)
  log_msg(nm, "done; columns:", paste(names(sc), collapse = ", "))
}

# ---- assemble the CSV from every model that has been scored ----
have <- ALL_MODELS[file.exists(file.path(OUT_DIR, sprintf("scores_%s.rds", ALL_MODELS)))]
if (length(have)) {
  scores <- do.call(cbind, lapply(have, function(nm) readRDS(file.path(OUT_DIR, sprintf("scores_%s.rds", nm)))))
  out <- cbind(meta, scores)
  write.csv(out, file.path(OUT_DIR, "latent_scores.csv"), row.names = FALSE)
  log_msg("wrote latent_scores.csv with models:", paste(have, collapse = ", "), "| rows:", nrow(out))
  print(head(out, 5))
}
