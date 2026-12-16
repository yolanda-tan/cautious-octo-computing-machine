# =====================================================================
# 13_score_vs_tests.R
# Compare the latent cognitive score (rescaled to mean 100, SD 15) with ordinary test scores.
#   1. SETTINGS         what to load, which score, which columns to keep
#   2. FREE SPACE       build any new columns you like (sums of items, ratios, ...)
#   3. everything else  merge, rescale, write the CSV, make the plots
# Output (in OUT_DIR): score_vs_tests.csv, and per test two PNGs:
#   density_<test>.png    every row as a 2D density, with the group means as a red line
#   bygroup_<test>.png    mean score per test value (or bin), thick bar = +/-1 SD of people,
#                         thin bar = 95% CI of the mean, point size = number of rows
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
OUT_TESTS  <- c(<HERE>)                                                             #    columns OR new ones made in >
PLOT_TESTS <- OUT_TESTS                                      # subset of OUT_TESTS to plot

MAX_GROUPS  <- 40    # a test with at most this many distinct values is grouped value by value, else binned
N_BINS      <- 20    # number of bins for tests with more distinct values than MAX_GROUPS
MIN_N_GROUP <- 10    # groups with fewer rows are left out of the error-bar plot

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
# TODO: 
add_columns <- function(d) {
  # ---- examples: delete, edit, or add your own ----
  d$faq    <- reverse(row_total(d, c("BILLS", "TAXES", "SHOPPING", "GAMES", "STOVE", 
			     "MEALPREP", "EVENTS", "PAYATTN", "REMDATES", "TRAVEL")), max = 30)   # which items count is up to you
  d$adas_m <- row_total(d, c("Q1SCORE", "Q2SCORE", "Q3TASK1", "Q3TASK2", "Q3TASK3", "Q4SCORE", "Q5SCORE", "Q6SCORE",
                             "Q8SCORE", "Q9SCORE", "Q10SCORE", "Q11SCORE","Q12SCORE", "Q13SCORE"))  
  d
}

# ------------------------------ 3. LOAD AND MERGE ------------------------------
dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)

lat <- read.csv(SCORES_PATH, stringsAsFactors = FALSE)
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
if (SCALE_MODE == "model") {
  d$cog_score    <- 100 + 15 * s
  d$cog_score_se <- 15 * se
} else if (SCALE_MODE == "reference") {
  ref <- eval(parse(text = REF_FILTER), d)
  ref[is.na(ref)] <- FALSE
  if (sum(ref) < 100) stop("Fewer than 100 reference rows match REF_FILTER: ", REF_FILTER)
  mu  <- mean(s[ref]); sdv <- sd(s[ref])
  d$cog_score    <- 100 + 15 * (s - mu) / sdv
  d$cog_score_se <- 15 * se / sdv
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

for (tst in PLOT_TESTS) {
  if (!is.numeric(d[[tst]])) { message("Skipping '", tst, "': not numeric"); next }
  dd <- d[!is.na(d[[tst]]) & !is.na(d$cog_score), ]
  nu <- length(unique(dd[[tst]]))
  if (nrow(dd) < 50 || nu < 3) { message("Skipping '", tst, "': too few rows or distinct values"); next }

  rho <- cor(dd[[tst]], dd$cog_score, method = "spearman")
  sub <- sprintf("n = %s rows, Spearman r = %.2f", format(nrow(dd), big.mark = ","), rho)
  sm  <- group_summary(dd[[tst]], dd$cog_score)
  sm_plot <- sm[sm$n >= MIN_N_GROUP, ]

  bw_x <- if (nu <= MAX_GROUPS) min(diff(sort(unique(dd[[tst]])))) else diff(range(dd[[tst]])) / 40
  bw_y <- diff(range(dd$cog_score)) / 40
  ylab <- "Cognitive score (100 = reference mean, 15 = SD)"

  p1 <- ggplot(dd, aes(x = .data[[tst]], y = cog_score)) +
    geom_bin2d(binwidth = c(bw_x, bw_y)) +
    scale_fill_viridis_c(trans = "log10", name = "Rows\n(log scale)") +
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
  cat("Plots saved for", tst, "\n")
}
cat("Done. Output is in", OUT_DIR, "\n")
