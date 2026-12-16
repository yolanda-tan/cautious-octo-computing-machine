# =====================================================================
# 13_icc.R
# Item characteristic curves for every item, for each final model (uni, bf2, bf4).
# Per model it writes two multi-page PDFs (12 items per page):
#   icc_<model>.pdf        expected item score (0-1) against the general factor
#   icc_trace_<model>.pdf  probability of each response category against the general factor
# Bifactor models: an item depends on the general factor AND its own specific factor. The
# expected-score plot therefore shows three lines (specific factor at -1, 0, +1 SD); the
# category plot shows the specific factor held at 0. General-only items have a single curve.
# Light script: needs only the saved models and cv_setup.rds.
# =====================================================================
suppressPackageStartupMessages({ library(mirt); library(ggplot2) })

OUT_DIR     <- "model_output/final"
# TODO: list of models ("uni", "bf2")
MODELS      <- c(<HERE>)
GRID        <- seq(-4, 4, length.out = 161)     # values of the general factor
SPEC_SHIFTS <- c(-1, 0, 1)                      # specific-factor values shown in the expected-score plot
PER_PAGE    <- 12                               # items per page (3 rows x 4 columns)
DRAW_TRACE  <- TRUE                             # also make the category-probability PDFs

setup <- readRDS("output/cv_setup.rds")

item_curves <- function(mod, j, item, spec_j, nfact) {
  it  <- extract.item(mod, j)
  has_spec <- nfact > 1 && !is.na(spec_j)
  shifts <- if (has_spec) SPEC_SHIFTS else 0
  tag <- if (nfact == 1) item else sprintf("%s  [%s]", item, if (is.na(spec_j)) "G" else paste0("S", spec_j))

  out <- lapply(shifts, function(sh) {
    Th <- matrix(0, length(GRID), nfact)
    Th[, 1] <- GRID                                         # general factor is the first dimension
    if (has_spec) Th[, 1 + spec_j] <- sh                    # this item's specific factor
    P <- probtrace(it, Th)
    K <- ncol(P)
    list(
      exp = data.frame(item = item, label = tag, theta = GRID,
                       score = as.numeric(P %*% (0:(K - 1))) / (K - 1), shift = sh),
      trace = if (sh == 0) data.frame(label = tag, theta = rep(GRID, K), prob = as.vector(P),
                                      category = factor(rep(0:(K - 1), each = length(GRID)))) else NULL
    )
  })
  list(exp = do.call(rbind, lapply(out, `[[`, "exp")),
       trace = do.call(rbind, lapply(out, `[[`, "trace")),
       label = tag)
}

overlay <- list()     # collects each model's expected-score curves for the overlay PDF

for (nm in MODELS) {
  f <- file.path(OUT_DIR, sprintf("%s_model.rds", nm))
  if (!file.exists(f)) { cat("No model file for", nm, "- skipping\n"); next }
  cat("Drawing curves for", nm, "\n")

  mod   <- readRDS(f)
  nfact <- extract.mirt(mod, "nfact")
  items <- extract.mirt(mod, "itemnames")
  spec  <- switch(nm, uni = NULL, bf2 = setup$spec2, bf3 = setup$spec3, bf4 = setup$spec4, bf5 = setup$spec5)
  xlab  <- if (nfact == 1) "Cognitive factor" else "General cognitive factor"

  res <- lapply(seq_along(items), function(j)
    item_curves(mod, j, items[j], if (is.null(spec)) NA else spec[[items[j]]], nfact))
  exp_all   <- do.call(rbind, lapply(res, `[[`, "exp"))
  trace_all <- do.call(rbind, lapply(res, `[[`, "trace"))
  labels    <- vapply(res, `[[`, "", "label")                 # item order, used for the pages
  exp_all$label   <- factor(exp_all$label,   levels = labels)
  trace_all$label <- factor(trace_all$label, levels = labels)
  exp_all$shift_f <- factor(exp_all$shift, levels = SPEC_SHIFTS,
                            labels = sprintf("specific %+g SD", SPEC_SHIFTS))
  pages <- split(labels, ceiling(seq_along(labels) / PER_PAGE))
  # for the overlay: one curve per item and model (bifactor: specific factor at 0)
  overlay[[nm]] <- data.frame(model = nm, exp_all[exp_all$shift == 0, c("item", "theta", "score")])

  # ---- expected item score ----
  pdf(file.path(OUT_DIR, sprintf("icc_%s.pdf", nm)), width = 11, height = 8.5)
  for (pg in pages) {
    d <- exp_all[exp_all$label %in% pg, ]
    d$label <- factor(d$label, levels = pg)
    p <- ggplot(d, aes(theta, score, color = shift_f, group = shift_f)) +
      geom_line(linewidth = 0.7) +
      facet_wrap(~ label, ncol = 4) +
      coord_cartesian(ylim = c(0, 1)) +
      scale_color_manual(values = c("#2166ac", "black", "#b2182b"), name = NULL) +
      labs(x = xlab, y = "Expected item score (0-1)", title = sprintf("%s: item characteristic curves", nm)) +
      theme_minimal(base_size = 9) +
      theme(legend.position = if (nfact > 1) "bottom" else "none", strip.text = element_text(size = 7))
    print(p)
  }
  dev.off()

  # ---- category probabilities ----
  if (DRAW_TRACE) {
    pdf(file.path(OUT_DIR, sprintf("icc_trace_%s.pdf", nm)), width = 11, height = 8.5)
    for (pg in pages) {
      d <- trace_all[trace_all$label %in% pg, ]
      d$label <- factor(d$label, levels = pg)
      p <- ggplot(d, aes(theta, prob, color = category)) +
        geom_line(linewidth = 0.6) +
        facet_wrap(~ label, ncol = 4) +
        scale_color_viridis_d(name = "Response\ncategory") +
        labs(x = xlab, y = "Probability of response",
             title = sprintf("%s: response category curves%s", nm,
                             if (nfact > 1) " (specific factor held at 0)" else "")) +
        theme_minimal(base_size = 9) +
        theme(strip.text = element_text(size = 7), legend.key.height = unit(0.3, "cm"))
      print(p)
    }
    dev.off()
  }
}

# ---- overlay: all models on one panel per item (expected score; bifactor curves at specific = 0) ----
if (length(overlay) >= 2) {
  ov <- do.call(rbind, overlay)
  ov$model <- factor(ov$model, levels = names(overlay))
  item_levels <- unique(ov$item)
  ov_pages <- split(item_levels, ceiling(seq_along(item_levels) / PER_PAGE))
  model_cols <- c(uni = "#1b9e77", bf2 = "#d95f02", bf4 = "#7570b3")

  pdf(file.path(OUT_DIR, "icc_overlay.pdf"), width = 11, height = 8.5)
  for (pg in ov_pages) {
    d <- ov[ov$item %in% pg, ]
    d$item <- factor(d$item, levels = pg)
    p <- ggplot(d, aes(theta, score, color = model, linetype = model)) +
      geom_line(linewidth = 0.7) +
      facet_wrap(~ item, ncol = 4) +
      coord_cartesian(ylim = c(0, 1)) +
      scale_color_manual(values = model_cols[levels(d$model)], name = NULL) +
      scale_linetype_discrete(name = NULL) +
      labs(x = "General cognitive factor", y = "Expected item score (0-1)",
           title = "Item characteristic curves, models overlaid",
           subtitle = "Bifactor curves are drawn with the item's specific factor at 0") +
      theme_minimal(base_size = 9) +
      theme(legend.position = "bottom", strip.text = element_text(size = 7))
    print(p)
  }
  dev.off()
  cat("Wrote icc_overlay.pdf with models:", paste(names(overlay), collapse = ", "), "\n")
}
cat("Done. PDFs are in", OUT_DIR, "\n")
