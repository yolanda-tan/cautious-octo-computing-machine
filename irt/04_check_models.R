# =====================================================================
# 5-fold cross-validation: unidimensional vs bifactor (2 and 4 subfactors)
# Inputs : training data (RDS from earlier file) + EFA results (RDS)
# Outputs: output/cv_results.rds / .csv, output/cv_summary.csv,
#          output/cv_setup.rds (items, specs, folds)
# =====================================================================

.libPaths(c("/home/username/R/x86_64-pc-linux-gnu-library/4.5", .libPaths()))
options(mc.cores = as.integer(Sys.getenv("SLURM_CPUS_PER_TASK", "1")))
source("00_setup.R")

# ---------------------------- CONFIG ---------------------------------
TRAIN_PATH   <- "output/split.rds"     # <- your training data (data.frame)
EFA_PATH     <- "output/efa_results.rds"    # list(R, N_use, keep, fits, pairN)
ID_COL       <- "<SUBJECT ID>"                        # <- person ID column in training data
EXTRA_ITEMS  <- c("<DROPPED>") # items not in the EFA to add as general-only, e.g. c("MMSE")
K_FOLDS      <- 5
SEED         <- 4
G_MIN        <- 0.2     # drop item if general loading < G_MIN AND specific loading < S_MIN
S_MIN        <- 0.2     # below this, item is general-factor-only
MIN_CAT_N    <- 30      # categories with fewer responses (whole training set) get merged
MASK_PROP    <- 0.30    # share of each held-out person's responses hidden for prediction
MIN_KEEP     <- 5       # held-out person needs >= this many unmasked responses
USE_PARALLEL <- FALSE
N_CORES      <- 7	# 192 cores / 25 folds = 7.68
FIT_FINAL    <- FALSE   # also fit all 5 models on the full training set at the end
# TODO: subject id 
id	     <- "<SUBJECT ID>" 

dir.create("model_output", showWarnings = FALSE)
if (USE_PARALLEL) mirtCluster(N_CORES)
set.seed(SEED)

# ---------------------------- LOAD -----------------------------------
efa   <- readRDS(EFA_PATH)
R     <- efa$R
N_use <- efa$N_use
stopifnot(!is.null(rownames(R)))

# columns that are NOT cognitive items
# TODO: non items
non_items <- c(id, "<VISIT CODE>", "<AGE>",
               "<EDUCATION>", "group_strat", "age_bin", "edu_bin")

data_binned <- readRDS("output/data_binned.rds") # same object the EFA file used
split_tbl    <- readRDS("output/split.rds")$train_people # subject id, group_strat, set, fold
train_people <- split_tbl[split_tbl$set == "train", ] # use your actual "train" label
train_items <- data_binned %>%
  filter(.data[[id]] %in% train_people[[id]]) %>%
  select(-any_of(setdiff(non_items, id))) %>%   # drop non-item columns but keep NACCID
  as.data.frame()
train <- merge(train_items, split_tbl[, c(id, "fold")], by = id)

dim(train)
anyDuplicated(train[[id]])             # >0 means several rows per person (repeat visits)
anyNA(train$fold)                    # should be FALSE
table(train$fold)                    # five folds, roughly balanced
sum(rownames(R) %in% names(train))   # should equal nrow(R)
nrow(R)

# ------------------- ITEM STRUCTURE FROM EFA/OMEGA --------------------
# omega() gives a Schmid-Leiman solution: a "g" column plus one column per
# specific factor (names end in "*"). nfactors = number of SPECIFIC factors.
get_spec <- function(R, nf, n_obs, g_min, s_min) { # runs omega on input matrix
  om  <- psych::omega(R, nfactors = nf, n.obs = n_obs, plot = FALSE)
  sl  <- om$schmid$sl # sl table
  g   <- abs(sl[, "g"]) # general loading
  S   <- abs(sl[, grep("\\*$", colnames(sl)), drop = FALSE]) # specific loadings
  s_max <- apply(S, 1, max) # strongest specific loading
  spec  <- apply(S, 1, which.max) # strongest specific factor
  spec[s_max < s_min] <- NA # general-factor-only if specific too small
  drop  <- rownames(sl)[g < g_min & s_max < s_min] # drop if weak on general and specific
  cat(sprintf("Dropped items (%d):\n", length(drop)))
  if (length(drop) > 0) {
    cat(paste0("  - ", drop, collapse = "\n"), "\n")
  } else {
    cat("  (none)\n")
  }
  invisible(list(spec = spec, drop = drop))
}

# runs get_spec for bifactor
# TODO: add however many s you need (bf models)
# example: s3 <- get_spec(R, 3, N_use, G_MIN, S_MIN)
s<N FACTORS> <- get_spec(R, <N FACTORS>, N_use, G_MIN, S_MIN)

# one common item set for all three models so the comparison is fair (update w/models)
efa_items  <- rownames(R)
# TODO: add s<N FACTORS>$drop for each model
drop_items <- Reduce(union, list(<HERE>)) # drop items flagged by all models
items_use  <- c(setdiff(efa_items, drop_items), setdiff(EXTRA_ITEMS, efa_items)) # add back in non efa items, set specific factors

missing_cols <- setdiff(items_use, names(train)) # item check for missing data
if (length(missing_cols)) stop("Not in training data: ", paste(missing_cols, collapse = ", "))
if (!ID_COL %in% names(train)) stop("ID_COL '", ID_COL, "' not found in training data")

# extra items get NA = general-factor-only
extend_spec <- function(spec) {
  out <- setNames(rep(NA_integer_, length(items_use)), items_use)
  common <- intersect(names(spec), items_use)
  out[common] <- spec[common]
  out
}

# TODO: update w/models
# example: spec2 <- extend_spec(s2$spec)
spec<N FACTORS> <- extend_spec(s<N FACTORS>$spec)

# ------------------------- PREPARE ITEM DATA --------------------------
# Items must be numeric/ordered. Merge sparse categories, recode to 0..K-1.
collapse_sparse <- function(x, min_n) { 
  x <- as.integer(factor(x)) # consecutive 1..K, NA stays NA
  if (all(is.na(x))) return(x)
  repeat { # merge smallest category into neighbour, rescales
    tb <- tabulate(x, nbins = max(x, na.rm = TRUE))
    K  <- length(tb)
    if (K <= 2 || min(tb) >= min_n) break
    j  <- which.min(tb)
    nb <- if (j == 1) 2 else if (j == K) K - 1 else if (tb[j - 1] <= tb[j + 1]) j - 1 else j + 1
    x[x == j] <- nb
    x <- as.integer(factor(x))
  }
  x - 1L
}

dat <- as.data.frame(lapply(train[, items_use, drop = FALSE], collapse_sparse, min_n = MIN_CAT_N)) 
saveRDS(dat, "output/cv_dat.rds")
n_cat <- sapply(dat, function(x) length(unique(na.omit(x)))) # runs collapse_sparse on all items

const <- names(n_cat)[n_cat < 2] # constant / empty items cannot be modelled
# (update w/models)
if (length(const)) {
  message("Dropping items with <2 categories: ", paste(const, collapse = ", "))
  dat   <- dat[, !names(dat) %in% const, drop = FALSE]
  # TODO: update spec names 
  # example: spec2 <- spec2[names(dat)]; spec3 <- spec3[names(dat)]
  spec<N FACTORS> <- spec<N FACTORS>[names(dat)]   
n_cat <- n_cat[names(dat)]
}

# renumber specific factors 1..S, leave no gaps (update w/models)
renum <- function(s) { r <- as.integer(factor(s)); names(r) <- names(s); r }
# TODO: renumber spec
# example: spec2 <- renum(spec2); spec3 <- renum(spec3)
spec<N FACTORS> <- renum(spec<N FACTORS>)
# TODO: add all specs (names(dat), names(spec2))
stopifnot(identical(names(dat), names(spec<N FACTORS>)), identical(names(dat), names(spec<N FACTORS>)))

itype <- ifelse(n_cat == 2, "2PL", "graded") # assigns item types

# print stuff (update w/models)
cat("Items:", ncol(dat), "| people/rows:", nrow(dat), "\n")
# TODO: print factor items
# example: cat("2-subfactor items per specific factor:\n"); print(table(spec2, useNA = "ifany"))
cat("<N FACTORS>-subfactor items per specific factor:\n"); print(table(spec<N FACTORS>, useNA = "ifany"))

# double check factors 
# TODO: update w/models (new chunk for each model)
om<N FACTORS> <- psych::omega(R, nfactors = <N FACTORS>, n.obs = N_use, plot = FALSE)
S<N FACTORS>  <- abs(om<N FACTORS>$schmid$sl[, grep("\\*$", colnames(om<N FACTORS>$schmid$sl)), drop = FALSE])
round(apply(S<N FACTORS>, <N FACTORS>, max), <N FACTORS>)
colSums(S<N FACTORS> >= 0.2)
table(apply(S<N FACTORS>, 1, which.max))     # which column wins each item

# ------------------------------ FOLDS ---------------------------------
# Split BY PERSON so one person's visits never sit in both train and test
folds <- as.integer(train$fold)
stopifnot(!anyNA(folds), setequal(unique(folds), 1:K_FOLDS))
cat("Rows per fold:", paste(table(folds), collapse = " "), "\n")

saveRDS(dat, "output/cv_dat.rds")

# saves whole setup
# TODO: put specs with spec<N FACTORS> = spec<N FACTORS> (yes i know it looks kinda stupid)
# example: spec2 = spec2, spec3 = spec3
saveRDS(list(items = names(dat), <HERE>,  
	     itype = itype, folds = folds, ids = train[[ID_COL]]), "output/cv_setup.rds")

# ----------------------- MODEL FITTING HELPERS -------------------------
# TODO: update w/models
# example:   bf5 = list(label = "Bifactor 5 sub",   spec = spec5)  
# delete uni if not using... unidimensional?
models <- list( # initialize models 
  uni = list(label = "Unidimensional",   spec = NULL),
  bf<N FACTORS> = list(label = "Bifactor <N FACTORS> sub",   spec = spec<N FACTORS>)
)

fit_model <- function(d, spec, pars = NULL) { # fits model
  if (is.null(spec)) {
    mirt(d, 1, itemtype = itype, pars = pars, verbose = FALSE)
  } else {
    bfactor(d, spec, itemtype = itype, pars = pars, verbose = FALSE)
  }
}

# Marginal log-likelihood of held-out people with item parameters FIXED at
# their training values. Returns NA if mirt cannot build the fixed-parameter
# model (e.g. an item category is absent from the test fold).
heldout_loglik <- function(mod, test_dat, spec) {
  tryCatch({ # computes masked values with item paramters from training folds
    sv <- mod2values(mod)
    sv$est <- FALSE
    m <- fit_model(test_dat, spec, pars = sv)
    as.numeric(extract.mirt(m, "logLik"))
  }, error = function(e) NA_real_)
}

# Predictive error on masked responses: hide MASK_PROP of each held-out
# person's answers, estimate their traits from the rest, predict the hidden ones
masked_error <- function(mod, test_dat, seed) {
  set.seed(seed)
  X    <- as.matrix(test_dat)
  obs  <- !is.na(X)
  M    <- obs & matrix(runif(length(X)) < MASK_PROP, nrow(X), ncol(X)) # masked answers
  Xin  <- X; Xin[M] <- NA
  ok   <- rowSums(!is.na(Xin)) >= MIN_KEEP & rowSums(M) > 0
  X <- X[ok, , drop = FALSE]; Xin <- Xin[ok, , drop = FALSE]; M <- M[ok, , drop = FALSE]
  
  J     <- ncol(X)
  nfact <- extract.mirt(mod, "nfact")
  sc    <- fscores(mod, method = "EAP", response.pattern = as.data.frame(Xin), QMC = TRUE) # estimates latent factor 
  Theta <- as.matrix(sc[, seq_len(nfact), drop = FALSE])
  
  ll_sum <- 0; se_sum <- 0; n <- 0 
  for (j in seq_len(J)) {
    rows <- which(M[, j]) # people whose items are hidden
    if (!length(rows)) next
    it <- extract.item(mod, j) 
    P  <- probtrace(it, Theta[rows, , drop = FALSE]) # probably of answers for each person
    K  <- ncol(P)
    x  <- X[rows, j]
    if (any(x > K - 1)) next # category unseen in training skipped
    p_obs  <- pmax(P[cbind(seq_along(rows), x + 1)], 1e-10) # probability of answers
    exp_sc <- as.numeric(P %*% (0:(K - 1))) / (K - 1) # expected score on 0-1 scale
    ll_sum <- ll_sum - sum(log(p_obs)) # negative log probability
    se_sum <- se_sum + sum((exp_sc - x / (K - 1))^2) # squared error between expected and actual on 0-1 scale
    n      <- n + length(rows)
  }
  c(logloss = ll_sum / n, rmse = sqrt(se_sum / n), n_masked = n)
}

# just for checking
stop("ran until time test")


######################################################################################################
# TIME TEST
######################################################################################################

# ---- timing converging fit cycles ----
N_SAMP    <- 10000
NCYC      <- 50      # cycles actually run in the test
CYC_FULL  <- 500     # cycles in the real run

mirtCluster(remove = TRUE)       # single-core timings (parallel is checked separately below)

length(unique(train[[id]]))
N_SAMP
n_ids    <- length(unique(train[[id]]))
set.seed(1)
samp_ids <- sample(unique(train[[id]]), min(N_SAMP, n_ids))
samp     <- dat[train[[id]] %in% samp_ids, ]


# update w/models
stopifnot(identical(names(samp), names(spec<N FACTORS>)),
          identical(names(samp), names(spec<N FACTORS>)))

time_stages <- function(spec, label, d, ncyc = NCYC) {
  fit_capped <- function() suppressWarnings(
    if (is.null(spec))
      mirt(d, 1, itemtype = itype, verbose = FALSE, 
           technical = list(NCYCLES = ncyc))
    else
      bfactor(d, spec, itemtype = itype, verbose = FALSE,
              technical = list(NCYCLES = ncyc))
  )
  cat(format(Sys.time()), "| fit", label, "\n")
  t_fit <- system.time(m <- fit_capped())
  cat(format(Sys.time()), "| loglik", label, "\n")
  t_ll  <- system.time(ll <- heldout_loglik(m, d, spec))
  cat(format(Sys.time()), "| masked", label, "\n")
  t_msk <- system.time(me <- masked_error(m, d, seed = 1))
  cat(format(Sys.time()), "| done", label, "\n")
  c(sec_per_cycle = t_fit[["elapsed"]] / ncyc,
    loglik        = t_ll[["elapsed"]],
    masked        = t_msk[["elapsed"]],
    check_logloss = me[["logloss"]])   # should be finite and sensible
}

# TODO: update w/models
# example: bf3 = time_stages(spec3, "bf3", samp),
timings <- rbind(
  uni = time_stages(NULL,  "uni", samp),
  bf<N FACTORS> = time_stages(spec<N FACTORS>, "bf<N FACTORS>", samp)
)
saveRDS(timings, "output/timings.rds")
round(timings, 2)


# ---- check if it scales linearly ----
# TODO: adjust sizes to be less than dataset total
check_scaling <- function(spec, sizes = c(1000, 2000, 4000, 8000, 12000), ncyc = 20) {
  set.seed(2)
  sapply(sizes, function(n) {
    d <- samp[sample(nrow(samp), n), ]
    system.time(suppressWarnings(
      bfactor(d, spec, itemtype = itype, verbose = FALSE,
              technical = list(NCYCLES = ncyc))
    ))[["elapsed"]] / ncyc
  })
}

# TODO: adjust sizes, change spec2 to smallest amount of factors for bf
sizes <- c(1000, 2000, 4000, 8000, 12000)
secs  <- check_scaling(spec2, sizes)
print(rbind(n = sizes, sec_per_cycle = round(secs, 2)))
b <- unname(coef(lm(log(secs) ~ log(sizes)))[2])
b     # 1 = cost proportional to N; below 1 = cost grows more slowly than N


# ---- checking if running parallel helps (it probably won't) ----
# TODO: can add higher number of cores to try if you have less folds/models
cores_to_try <- c(1, 4, 8)

timing <- sapply(cores_to_try, function(n) {
  if (n > 1) mirtCluster(n)
  # TODO: add model with smallest factor count (ex: spec2)
  t <- system.time(suppressWarnings(
    bfactor(samp, <HERE>, itemtype = itype, verbose = FALSE,
            technical = list(NCYCLES = 10))))[["elapsed"]] / 10
  if (n > 1) mirtCluster(remove = TRUE)
  t
})
setNames(timing, cores_to_try)

# ---- walltime estimate ----
# TODO: change scale as needed
SCALE_EXP <- 1      # or replace with b from checking linear scaling for a more optimistic estimate

n_train_full <- 0.8 * nrow(dat)
n_test_full  <- 0.2 * nrow(dat)

est <- data.frame(
  model       = rownames(timings),
  fit_hours   = timings[, "sec_per_cycle"] *
    (n_train_full / nrow(samp))^SCALE_EXP * CYC_FULL / 3600,
  score_hours = (timings[, "loglik"] + timings[, "masked"]) *
    (n_test_full / nrow(samp)) / 3600     # scoring grows with people, so factor 1
)
est$hours_per_fold  <- est$fit_hours + est$score_hours
est$hours_all_folds <- est$hours_per_fold * 5
print(est, digits = 3)
# hours_per_fold = walltime for each model. use highest estimate


