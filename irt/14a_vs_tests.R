# =====================================================================
# 14_score_vs_tests.R
# Compare the latent cognitive score (rescaled to mean 100, SD 15) with ordinary test scores.
#   1. SETTINGS         what to load, which score, which columns to keep
#   2. FREE SPACE       build any new columns you like (sums of items, ratios, ...)
#   3. everything else  merge, rescale, write the CSV, make the plots
# Output (in OUT_DIR): score_vs_tests.csv, and per test two PNGs:
#   density_<test>.png    every row as a 2D density, with the group means as a red line
#   bygroup_<test>.png    mean score per test value (or bin), thick bar = +/-1 SD of people,
#                         thin bar = 95% CI of the mean, point size = number of rows
#   reverse_<test>.png    the other direction: mean TEST score at each cognitive-score band
#   crosswalk_<test>.csv  equipercentile crosswalk: each test value and the cognitive score at the same percentile
#   For tests built from items that are IN the model (IRT_TESTS below) also:
#   irt_crosswalk_<test>.csv / irt_expected_<test>.csv / irt_vs_equipercentile_<test>.png
#                         model-based crosswalk from the item characteristic curves (see IRT settings)
# =====================================================================
suppressPackageStartupMessages(library(ggplot2))

# ------------------------------ 1. SETTINGS ------------------------------
# TODO: subject id
id <- "<SUBJECT ID>"
# TODO: visit code
visit <- "<VISIT CODE>"
# TODO: visit code
SCORES_PATH <- "model_output/final/latent_scores.csv"   # from 10_latent_scores.R
# TODO: path to unbinned data
RAW_PATH    <- ""    # <- UNBINNED data with the test columns / demographics (.rds or .csv)
OUT_DIR     <- "model_output/final/score_vs_tests"

# TODO: model with which to score (ex: bf3_general)
SCORE_COL   <- "<HERE>"     # latent score to use: "uni_theta", "bf2_general", "bf4_general", ...
FLIP        <- FALSE             # flips the LATENT score for ALL tests (only if higher scores turned out to mean WORSE cognition).
                                 # To flip ONE test (e.g. CDR, where higher = worse) use reverse() in add_columns() below.
SCALE_MODE  <- "model"           # "model":     100 + 15 * score  (the model's own metric: mean 0, SD 1)
                                 # "reference": standardise to the mean/SD of the REF_FILTER rows first
# TODO: Set clinical normal. If no clinical normal, keep as is. 
REF_FILTER  <- "NACCUDSD == 1"   # only for "reference": any R condition on the merged table (check the coding)

# TODO: set rows and visits to use
USE_SET     <- c("train", "test")   # which rows to include
PER_PERSON  <- "all"             # "all" visits, or "first" / "last" visit per person

# TODO: set visit code. If no visit code, PER_PERSON needs to use all
VISIT_ORDER <- "<HERE>"        # column that orders a person's visits (for "first" / "last")
MIN_ANSWERED <- 1                # drop rows that answered fewer latent-model items than this

# TODO: demographic columns (ex: "NACCAGE")
DEMO_COLS  <- c(<HERE>)   # <- demographics to put in the CSV
# TODO: tests to inspect (ex: "mmse")
OUT_TESTS  <- c(<HERE>)                                                             #    columns OR new ones made in section 2
PLOT_TESTS <- OUT_TESTS                                      # subset of OUT_TESTS to plot

MAX_GROUPS  <- 40    # a test with at most this many distinct values is grouped value by value, else binned
N_BINS      <- 20    # number of bins for tests with more distinct values than MAX_GROUPS
MIN_N_GROUP <- 10    # groups with fewer rows are left out of the error-bar plot
REVERSE_OUTPUTS <- TRUE  # also write the reverse-direction plot and the equipercentile crosswalk table
DENSITY_TRANS <- "log10"  # colour scale of the density plot: "log10", "sqrt" or "identity" (plain counts)

# ---- IRT-based crosswalk: only for tests made of items that are IN the fitted model ----
# name = the test column (as in OUT_TESTS), value = the model item(s) it is made of (the test = their sum)
# TODO: what is each test made of? adjust as needed
IRT_TESTS <- list(moca = c("MOCATRAI", "MOCACUBE", "MOCACLOC", "MOCACLON", "MOCACLOH",
                              "MOCANAMI", "MOCADIGI", "MOCALETT", "MOCASER7",
                              "MOCAREPE", "MOCAFLUE", "MOCAABST", "MOCARECN",
                              "MOCAORDT", "MOCAORMO", "MOCAORYR", "MOCAORDY", "MOCAORPL", "MOCAORCT"),   # which items count is up to you
		  digit_span = c("DIGIFLEN", "DIGIBLEN"),
		  mmse = "NACCMMSEB",
		  logimem_immediate = "LOGIMEMB",
		  logimem_delayed = "MEMUNITSB",
		  cdr_global = "cdr_global")
# model item -> raw column, only where the names differ (items not listed use the raw column of the same name)
# TODO: equate binned to raw
ITEM_TO_RAW <- c(NACCMMSEB = "NACCMMSE", LOGIMEMB = "LOGIMEM", MEMUNITSB = "MEMUNITS")
IRT_MODEL_DIR <- "model_output/final"            # where <model>_model.rds lives
IRT_SETUP_PATH <- "output/cv_setup.rds"          # item list, specs, ids
IRT_DAT_PATH   <- "output/cv_dat.rds"            # coded training items (the model's response categories)
IRT_TEST_PATH  <- "output/test_dat.rds"          # coded test items
raw_col <- function(item) if (item %in% names(ITEM_TO_RAW)) ITEM_TO_RAW[[item]] else item

# ------------------------------ 2. FREE SPACE ------------------------------
# Helpers you can use inside add_columns():
#   set_na(d, cols, codes)              turn missing / not-administered codes into NA
#   row_total(d, cols, min_answered)    sum across columns; NA if fewer than min_answered are present
#   row_mean(d, cols, min_answered)     same, but the mean
#   reverse(x, max, min = 0)            turn a 'higher = worse' column into 'higher = better'
set_na <- function(d, cols, codes) {
  for (cl in cols) d[[cl]][d[[cl]] %in% codes] <- NA
  d
}
row_total <- function(d, cols, min_answered = length(cols)) {
  m   <- as.matrix(d[, cols, drop = FALSE])
  tot <- rowSums(m, na.rm = TRUE)
  tot[rowSums(!is.na(m)) < min_answered] <- NA
  tot
}
row_mean <- function(d, cols, min_answered = length(cols)) {
  m  <- as.matrix(d[, cols, drop = FALSE])
  mu <- rowMeans(m, na.rm = TRUE)
  mu[rowSums(!is.na(m)) < min_answered] <- NA
  mu
}

reverse <- function(x, max, min = 0) max + min - x     # e.g. reverse(CDR sum of boxes, max = 18)

# d = the raw table. Add as many columns as you like, then list them in OUT_TESTS above.
# NACC-style data usually uses codes such as -4, 88, 95-98, 99 for missing / not administered:
# convert them to NA BEFORE summing (check your data dictionary for the right codes per column).
# TODO: form each item in OUT_TESTS, how is it made up? adjust as needed
add_columns <- function(d) {
  d$moca    <- row_total(d, c("MOCATRAI", "MOCACUBE", "MOCACLOC", "MOCACLON", "MOCACLOH",
                              "MOCANAMI", "MOCADIGI", "MOCALETT", "MOCASER7",
                              "MOCAREPE", "MOCAFLUE", "MOCAABST", "MOCARECN",
                              "MOCAORDT", "MOCAORMO", "MOCAORYR", "MOCAORDY", "MOCAORPL", "MOCAORCT"))   # which items count is up to you
  d$digit_span <- d$DIGIFLEN + d$DIGIBLEN
  d$mmse <- d$NACCMMSE
  d$logimem_immediate <- d$LOGIMEM
  d$logimem_delayed <- d$MEMUNITS
  d$cdr_global <- reverse(d$cdr_global, max = 3)
  d
}

# ------------------------------ 3. LOAD AND MERGE ------------------------------
dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)

lat <- read.csv(SCORES_PATH, stringsAsFactors = FALSE)

if (length(IRT_TESTS)) {
  suppressPackageStartupMessages(library(mirt))
  irt_setup <- readRDS(IRT_SETUP_PATH)
  irt_dat   <- readRDS(IRT_DAT_PATH)
  irt_tst   <- readRDS(IRT_TEST_PATH)
  model_items <- unique(unlist(IRT_TESTS))
  not_in_model <- setdiff(model_items, irt_setup$items)
  if (length(not_in_model)) stop("Not items of the fitted model: ", paste(not_in_model, collapse = ", "))
  # the scores file has the training rows first and then the test rows, in the order of the coded data
  stopifnot(nrow(lat) == nrow(irt_dat) + nrow(irt_tst$dat),
            all(as.character(lat[[id]]) == as.character(c(irt_setup$ids, irt_tst$ids))))
  for (it in model_items) lat[[paste0(".code_", it)]] <- c(irt_dat[[it]], irt_tst$dat[[it]])
}
raw <- if (grepl("\\.csv$", RAW_PATH, ignore.case = TRUE)) read.csv(RAW_PATH, stringsAsFactors = FALSE) else readRDS(RAW_PATH)
raw <- as.data.frame(add_columns(as.data.frame(raw)))

SE_COL <- paste0(SCORE_COL, "_se")
stopifnot(SCORE_COL %in% names(lat), SE_COL %in% names(lat), "n_answered" %in% names(lat))

KEY <- intersect(c(id, visit), intersect(names(lat), names(raw)))
if (!id %in% KEY) stop("NACCID must be in both the scores file and the raw data")
if (!visit %in% KEY)
  warning("No visit column in common: matching on NACCID only, which is wrong for people with several visits.")
if (anyDuplicated(raw[, KEY, drop = FALSE]))
  stop("The raw data has several rows per ", paste(KEY, collapse = " + "), ": the merge would duplicate rows.")

# columns that exist in both tables (other than the key) come from the scores file
raw <- raw[, !(names(raw) %in% setdiff(names(lat), KEY)), drop = FALSE]
d   <- merge(lat, raw, by = KEY, all.x = TRUE, sort = FALSE)
stopifnot(nrow(d) == nrow(lat))
if (length(IRT_TESTS)) {
  need_raw <- vapply(unique(unlist(IRT_TESTS)), raw_col, "")
  miss_raw <- setdiff(need_raw, names(d))
  if (length(miss_raw)) stop("Raw columns needed for the IRT crosswalk are missing: ", paste(miss_raw, collapse = ", "))
}

missing_cols <- setdiff(c(DEMO_COLS, OUT_TESTS, PLOT_TESTS), names(d))
if (length(missing_cols))
  stop("These columns are not in the merged table (check the names, and that new ones are made in add_columns): ",
       paste(missing_cols, collapse = ", "))

# ------------------------------ 4. ROW SELECTION ------------------------------
d <- d[d$set %in% USE_SET, ]
d <- d[!is.na(d$n_answered) & d$n_answered >= MIN_ANSWERED, ]
d <- d[!is.na(d[[SCORE_COL]]), ]
if (PER_PERSON != "all") {
  d <- d[order(d[[id]], d[[VISIT_ORDER]]), ]
  d <- d[if (PER_PERSON == "first") !duplicated(d[[id]]) else !duplicated(d[[id]], fromLast = TRUE), ]
}
cat("Rows used:", nrow(d), "| people:", length(unique(d[[id]])), "\n")

# ------------------------------ 5. RESCALE THE SCORE ------------------------------
s  <- d[[SCORE_COL]]
se <- d[[SE_COL]]
if (FLIP) s <- -s
sgn <- if (FLIP) -1 else 1
if (SCALE_MODE == "model") {
  d$cog_score    <- 100 + 15 * s
  d$cog_score_se <- 15 * se
  ref_mask <- rep(TRUE, nrow(d))        # every row defines the scale
  cog_a <- 100; cog_b <- 15 * sgn       # cognitive score = cog_a + cog_b * (model score)
} else if (SCALE_MODE == "reference") {
  ref <- eval(parse(text = REF_FILTER), d)
  ref[is.na(ref)] <- FALSE
  ref_mask <- ref
  if (sum(ref) < 100) stop("Fewer than 100 reference rows match REF_FILTER: ", REF_FILTER)
  mu  <- mean(s[ref]); sdv <- sd(s[ref])
  d$cog_score    <- 100 + 15 * (s - mu) / sdv
  d$cog_score_se <- 15 * se / sdv
  cog_a <- 100 - 15 * mu / sdv; cog_b <- 15 * sgn / sdv
  cat(sprintf("Reference group: %d rows; raw mean %.3f, SD %.3f\n", sum(ref), mu, sdv))
} else stop("SCALE_MODE must be 'model' or 'reference'")
d$latent_score <- s

cat("\nRescaled score: mean and SD (the model assumes ~100 and ~15 in the population it was fitted on)\n")
print(aggregate(cog_score ~ set, data = d, FUN = function(v) c(mean = mean(v), sd = sd(v), n = length(v))))

# ------------------------------ 6. WRITE THE CSV ------------------------------
out_cols <- unique(c(KEY, "set", DEMO_COLS, OUT_TESTS, "latent_score", "cog_score", "cog_score_se", "n_answered"))
write.csv(d[, out_cols], file.path(OUT_DIR, "score_vs_tests.csv"), row.names = FALSE)
cat("Wrote", file.path(OUT_DIR, "score_vs_tests.csv"), "\n")

# ------------------------------ 7. CORRELATIONS ------------------------------
cors <- do.call(rbind, lapply(OUT_TESTS, function(tst) {
  ok <- !is.na(d[[tst]]) & !is.na(d$cog_score) & is.numeric(d[[tst]])
  data.frame(test = tst, n = sum(ok),
             pearson  = if (sum(ok) > 2) cor(d[[tst]][ok], d$cog_score[ok]) else NA,
             spearman = if (sum(ok) > 2) cor(d[[tst]][ok], d$cog_score[ok], method = "spearman") else NA)
}))
cat("\nCorrelation of each test with the cognitive score:\n"); print(cors, digits = 3)
if (any(cors$spearman < -0.3, na.rm = TRUE))
  cat("NOTE: a clearly negative correlation means either the test is scored 'higher = worse' or the latent scale is flipped (FLIP).\n")

# ------------------------------ 8. PLOTS ------------------------------
group_summary <- function(x, y) {
  g <- if (length(unique(x)) <= MAX_GROUPS) factor(x) else
    cut(x, breaks = unique(quantile(x, seq(0, 1, length.out = N_BINS + 1))), include.lowest = TRUE)
  rows <- lapply(split(seq_along(x), g), function(i) {
    if (!length(i)) return(NULL)
    data.frame(x = mean(x[i]), mean = mean(y[i]),
               sd = if (length(i) > 1) sd(y[i]) else NA_real_, n = length(i))
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out$ci <- 1.96 * out$sd / sqrt(out$n)
  out
}

dens_name <- switch(DENSITY_TRANS, log10 = "Rows\n(log scale)", sqrt = "Rows\n(sqrt scale)", "Rows")
curves <- list()     # per test: mean cognitive score against the test put on the 100/15 scale
cw_all <- list()     # per test: the equipercentile crosswalk

# ---- IRT helpers: expected raw test score as a function of the general factor ----
irt_model <- NULL; spec_all <- NULL
if (length(IRT_TESTS)) {
  MODEL_NM  <- sub("_.*$", "", SCORE_COL)
  irt_model <- readRDS(file.path(IRT_MODEL_DIR, sprintf("%s_model.rds", MODEL_NM)))
  spec_all  <- if (MODEL_NM == "uni") NULL else irt_setup[[sub("^bf", "spec", MODEL_NM)]]
}
THETA_GRID <- seq(-4.5, 4.5, length.out = 181)

# category probabilities for one item at each value of the general factor; for a bifactor item the
# specific factor is integrated out (averaged over its standard normal distribution)
item_probs <- function(itm, nfact, spec_j) {
  if (nfact > 1 && !is.na(spec_j)) {
    nodes <- seq(-4, 4, length.out = 41)
    w <- dnorm(nodes); w <- w / sum(w)
    P <- NULL
    for (q in seq_along(nodes)) {
      Th <- matrix(0, length(THETA_GRID), nfact)
      Th[, 1] <- THETA_GRID
      Th[, 1 + spec_j] <- nodes[q]
      Pq <- w[q] * probtrace(itm, Th)
      P <- if (is.null(P)) Pq else P + Pq
    }
    P
  } else {
    Th <- matrix(0, length(THETA_GRID), nfact)
    Th[, 1] <- THETA_GRID
    probtrace(itm, Th)
  }
}

# expected value of the test (the sum of its items' raw scores) at each level of the cognitive score
irt_curve <- function(its) {
  nfact <- extract.mirt(irt_model, "nfact")
  nms   <- extract.mirt(irt_model, "itemnames")
  expected <- rep(0, length(THETA_GRID))
  for (it in its) {
    j    <- match(it, nms)
    code <- d[[paste0(".code_", it)]]
    rawv <- d[[raw_col(it)]]
    ok   <- !is.na(code) & !is.na(rawv)
    itm  <- extract.item(irt_model, j)
    K    <- ncol(probtrace(itm, matrix(0, 1, nfact)))
    # raw score that goes with each response category: the mean raw value of the rows in that category
    cm   <- tapply(rawv[ok], factor(code[ok], levels = 0:(K - 1)), mean)
    if (anyNA(cm)) stop("Item ", it, ": a response category has no rows with a raw value")
    spec_j   <- if (nfact > 1) spec_all[[it]] else NA
    expected <- expected + as.numeric(item_probs(itm, nfact, spec_j) %*% as.numeric(cm))
  }
  out <- data.frame(cog = cog_a + cog_b * THETA_GRID, expected = expected)
  out <- out[order(out$cog), ]
  dv  <- diff(out$expected)
  if (!(all(dv >= -1e-8) || all(dv <= 1e-8)))
    warning("The expected score is not monotone in the cognitive score for: ", paste(its, collapse = " + "))
  out
}

for (tst in PLOT_TESTS) {
  if (!is.numeric(d[[tst]])) { message("Skipping '", tst, "': not numeric"); next }
  dd <- d[!is.na(d[[tst]]) & !is.na(d$cog_score), ]
  nu <- length(unique(dd[[tst]]))
  if (nrow(dd) < 50 || nu < 3) { message("Skipping '", tst, "': too few rows or distinct values"); next }

  rho <- cor(dd[[tst]], dd$cog_score, method = "spearman")
  sub <- sprintf("n = %s rows, Spearman r = %.2f", format(nrow(dd), big.mark = ","), rho)
  sm  <- group_summary(dd[[tst]], dd$cog_score)
  sm_plot <- sm[sm$n >= MIN_N_GROUP, ]
  # the test expressed on the same 100/15 scale as the cognitive score (for the all-tests figure)
  mu_t <- mean(d[[tst]][ref_mask], na.rm = TRUE); sd_t <- sd(d[[tst]][ref_mask], na.rm = TRUE)
  if (is.finite(sd_t) && sd_t > 0) {
    sm100 <- group_summary(100 + 15 * (dd[[tst]] - mu_t) / sd_t, dd$cog_score)
    curves[[tst]] <- data.frame(test = tst, sm100[sm100$n >= MIN_N_GROUP, ])
  }

  bw_x <- if (nu <= MAX_GROUPS) min(diff(sort(unique(dd[[tst]])))) else diff(range(dd[[tst]])) / 40
  bw_y <- diff(range(dd$cog_score)) / 40
  ylab <- "Cognitive score (100 = reference mean, 15 = SD)"

  p1 <- ggplot(dd, aes(x = .data[[tst]], y = cog_score)) +
    geom_bin2d(binwidth = c(bw_x, bw_y)) +
    scale_fill_viridis_c(trans = DENSITY_TRANS, name = dens_name) +
    geom_hline(yintercept = 100, linetype = "dashed", color = "grey40") +
    geom_line(data = sm_plot, aes(x = x, y = mean), color = "red", linewidth = 0.8, inherit.aes = FALSE) +
    geom_point(data = sm_plot, aes(x = x, y = mean), color = "red", size = 1.3, inherit.aes = FALSE) +
    labs(x = tst, y = ylab, title = paste("Cognitive score vs", tst), subtitle = sub) +
    theme_minimal(base_size = 11)
  ggsave(file.path(OUT_DIR, sprintf("density_%s.png", tst)), p1, width = 7.5, height = 5.5, dpi = 200)

  p2 <- ggplot(sm_plot, aes(x, mean)) +
    geom_hline(yintercept = 100, linetype = "dashed", color = "grey40") +
    geom_linerange(aes(ymin = mean - sd, ymax = mean + sd), linewidth = 1.6, color = "grey70") +
    geom_linerange(aes(ymin = mean - ci, ymax = mean + ci), linewidth = 0.6, color = "black", na.rm = TRUE) +
    geom_point(aes(size = n), color = "#2166ac") +
    scale_size_area(max_size = 5, name = "Rows") +
    labs(x = tst, y = ylab, title = paste("Cognitive score by", tst),
         subtitle = paste0(sub, ". Thick grey bar = mean +/- 1 SD of people; thin black bar = 95% CI of the mean")) +
    theme_minimal(base_size = 11)
  ggsave(file.path(OUT_DIR, sprintf("bygroup_%s.png", tst)), p2, width = 7.5, height = 5.5, dpi = 200)

  if (REVERSE_OUTPUTS) {
    # ---- reverse direction: what TEST score goes with each cognitive score? ----
    sm_rev <- group_summary(dd$cog_score, dd[[tst]])      # bins of the cognitive score, summarising the test
    sm_rev <- sm_rev[sm_rev$n >= MIN_N_GROUP, ]
    p3 <- ggplot(sm_rev, aes(x, mean)) +
      geom_vline(xintercept = 100, linetype = "dashed", color = "grey40") +
      geom_linerange(aes(ymin = mean - sd, ymax = mean + sd), linewidth = 1.6, color = "grey70") +
      geom_linerange(aes(ymin = mean - ci, ymax = mean + ci), linewidth = 0.6, color = "black", na.rm = TRUE) +
      geom_point(aes(size = n), color = "#2166ac") +
      scale_size_area(max_size = 5, name = "Rows") +
      labs(x = "Cognitive score (100 = reference mean, 15 = SD)", y = paste("Mean", tst),
           title = paste(tst, "by cognitive score band"),
           subtitle = paste0(sub, ". Thick grey bar = mean +/- 1 SD of people; thin black bar = 95% CI of the mean")) +
      theme_minimal(base_size = 11)
    ggsave(file.path(OUT_DIR, sprintf("reverse_%s.png", tst)), p3, width = 7.5, height = 5.5, dpi = 200)

    # ---- equipercentile crosswalk: match the two distributions percentile by percentile ----
    tb <- table(dd[[tst]])
    N  <- sum(tb)
    pm <- as.numeric(cumsum(tb) / N - 0.5 * tb / N)        # mid-percentile of each test value (handles ties)
    cw <- data.frame(test_value = as.numeric(names(tb)),
                     n = as.integer(tb),
                     percentile = round(100 * pm, 1),
                     equivalent_cog_score = round(as.numeric(quantile(dd$cog_score, probs = pm, names = FALSE)), 1))
    write.csv(cw, file.path(OUT_DIR, sprintf("crosswalk_%s.csv", tst)), row.names = FALSE)
    cw_all[[tst]] <- data.frame(test = tst, cw)
  }

  if (tst %in% names(IRT_TESTS)) {
    cx <- irt_curve(IRT_TESTS[[tst]])
    # forward: cognitive score -> expected test score
    cg  <- seq(50, 150, by = 5)
    fwd <- data.frame(cog_score = cg,
                      expected_test_score = round(approx(cx$cog, cx$expected, xout = cg)$y, 2))
    write.csv(fwd, file.path(OUT_DIR, sprintf("irt_expected_%s.csv", tst)), row.names = FALSE)

    # reverse: test value -> cognitive score at which the model-expected test score equals it
    vals    <- sort(unique(dd[[tst]]))
    irt_cog <- approx(cx$expected, cx$cog, xout = vals, ties = mean)$y
    eq_cog  <- if (REVERSE_OUTPUTS) cw$equivalent_cog_score[match(vals, cw$test_value)] else NA_real_
    xw <- data.frame(test_value = vals,
                     n = as.integer(table(factor(dd[[tst]], levels = vals))),
                     equipercentile_cog_score = eq_cog,
                     irt_cog_score = round(irt_cog, 1))
    write.csv(xw, file.path(OUT_DIR, sprintf("irt_crosswalk_%s.csv", tst)), row.names = FALSE)

    long <- rbind(data.frame(x = xw$test_value, y = xw$equipercentile_cog_score, method = "Equipercentile"),
                  data.frame(x = xw$test_value, y = xw$irt_cog_score, method = "IRT model"))
    p6 <- ggplot(long, aes(x, y, color = method)) +
      geom_hline(yintercept = 100, linetype = "dashed", color = "grey60") +
      geom_point(data = sm_plot, aes(x = x, y = mean), inherit.aes = FALSE,
                 color = "grey40", shape = 1, size = 2) +
      geom_line(linewidth = 0.8, na.rm = TRUE) +
      geom_point(size = 1.3, na.rm = TRUE) +
      scale_color_manual(values = c("Equipercentile" = "#2166ac", "IRT model" = "#b2182b"), name = NULL) +
      labs(x = tst, y = "Equivalent cognitive score",
           title = paste("Two crosswalks for", tst),
           subtitle = "Grey circles = observed mean cognitive score at each test value. IRT: no value where the test cannot reach it.") +
      theme_minimal(base_size = 11) + theme(legend.position = "bottom")
    ggsave(file.path(OUT_DIR, sprintf("irt_vs_equipercentile_%s.png", tst)), p6, width = 7.5, height = 5.5, dpi = 200)
  }
  cat("Plots saved for", tst, "\n")
}
# ---- all tests on one scale ----
if (length(curves) >= 2) {
  ac  <- do.call(rbind, curves)
  rng <- range(c(ac$x, ac$mean), na.rm = TRUE)
  p4 <- ggplot(ac, aes(x, mean, color = test)) +
    geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "grey50") +
    geom_line(linewidth = 0.8) +
    geom_point(aes(size = n), alpha = 0.6) +
    scale_size_area(max_size = 4, name = "Rows") +
    coord_equal(xlim = rng, ylim = rng) +
    labs(x = "Test score, put on the same scale (100 = reference mean, 15 = SD)",
         y = "Mean cognitive score", color = "Test",
         title = "All tests on one scale",
         subtitle = "Each line: mean cognitive score at each level of the test. Dashed line = perfect agreement (slope 1)") +
    theme_minimal(base_size = 11)
  ggsave(file.path(OUT_DIR, "all_tests_one_scale.png"), p4, width = 8, height = 7, dpi = 200)
}

# ---- crosswalk ladder: every test's values placed on the cognitive-score axis ----
if (length(cw_all) >= 1) {
if ("cdr_global" %in% names(cw_all)) {
    # Undo reverse(..., max = 3) for display on the ladder only: 0 -> 3, 3 -> 0
    cw_all[["cdr_global"]]$test_value <- reverse(cw_all[["cdr_global"]]$test_value, max = 3)
  }
  cwa <- do.call(rbind, cw_all)
  cwa$test <- factor(cwa$test, levels = rev(names(cw_all)))
  p5 <- ggplot(cwa, aes(equivalent_cog_score, test)) +
    geom_vline(xintercept = 100, linetype = "dashed", color = "grey40") +
    geom_text(aes(label = test_value), size = 2.6, check_overlap = TRUE) +
    labs(x = "Cognitive score (100 = reference mean, 15 = SD)", y = NULL,
         title = "Equivalent test scores on the cognitive-score scale",
         subtitle = "Each number is a test value, placed at the cognitive score with the same percentile in this sample") +
    theme_minimal(base_size = 11)
  ggsave(file.path(OUT_DIR, "crosswalk_ladder.png"), p5, width = 10,
         height = max(3, 0.9 * length(cw_all) + 1.5), dpi = 200)
}

cat("Done. Output is in", OUT_DIR, "\n")
