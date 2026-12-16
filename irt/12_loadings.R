# =====================================================================
# 11_loadings.R
# What loads on what in the final bifactor models (bf2, bf4).
# In a bifactor model every item loads on the GENERAL factor, and on at most ONE specific
# factor (the one assigned by spec2 / spec4). All other cross-loadings are fixed at zero by
# design, so "which factor an item is on" is the assignment, and the loadings say how strongly.
# Output: model_output/final/loadings_<model>.csv and printed summaries.
# =====================================================================
suppressPackageStartupMessages({ library(mirt); library(ggplot2) })

setup   <- readRDS("output/cv_setup.rds")
OUT_DIR <- "model_output/final"

# Optional: your own names for the specific factors, in order S1, S2, ... (NULL = keep S1, S2, ...)
# Decide them from the item lists this script prints, then rerun.
# TODO: any factor names 
# bf<N FACTORS> = NULL (for no name)
# bf<N FACTORS> = c("name", "name")
FACTOR_NAMES <- list(
)

# TODO: add factors ("bf2", "bf3")
for (nm in c(<HERE>)) {
  f <- file.path(OUT_DIR, sprintf("%s_model.rds", nm))
  if (!file.exists(f)) { cat("No model file for", nm, "- skipping\n"); next }
  spec_name <- sub("^bf", "spec", nm)
    if (is.null(setup[[spec_name]])) {
      cat("No spec '", spec_name, "' in setup for ", nm, " - skipping\n", sep = "")
      next
  }
  cat("\n==================== ", nm, " ====================\n", sep = "")

  mod  <- readRDS(f)
  spec <- setup[[spec_name]]   # item -> specific factor number (NA = general only)

  # standardized loadings, unrotated (bifactor structure is already fixed by the model)
  S  <- summary(mod, rotate = "none", verbose = FALSE)
  Lm <- as.matrix(S$rotF)
  if (is.null(rownames(Lm))) rownames(Lm) <- names(spec)
  stopifnot(setequal(rownames(Lm), names(spec)))
  spec <- spec[rownames(Lm)]

  cat("Columns of the loading matrix (first should be the general factor):",
      paste(colnames(Lm), collapse = ", "), "\n")

  K    <- ncol(Lm) - 1                       # number of specific factors
  gen  <- Lm[, 1]                            # general loading
  spc  <- Lm[, -1, drop = FALSE]             # specific loadings, one column per specific factor
  stopifnot(K == length(na.omit(unique(spec))))

  spec_load <- rep(NA_real_, nrow(Lm))
  ok <- which(!is.na(spec))
  spec_load[ok] <- spc[cbind(ok, spec[ok])]

  fn <- FACTOR_NAMES[[nm]]
  if (!is.null(fn)) stopifnot(length(fn) == K)
  label <- function(k) if (is.null(fn)) paste0("S", k) else fn[k]

  tab <- data.frame(
    item              = rownames(Lm),
    assigned_specific = spec,
    specific_name     = ifelse(is.na(spec), "general only", vapply(spec, function(k) if (is.na(k)) NA_character_ else label(k), "")),
    general_loading   = round(gen, 3),
    specific_loading  = round(spec_load, 3),
    communality       = round(rowSums(Lm^2), 3),
    row.names = NULL
  )
  tab <- tab[order(is.na(tab$assigned_specific), tab$assigned_specific, -abs(tab$specific_loading)), ]
  write.csv(tab, file.path(OUT_DIR, sprintf("loadings_%s.csv", nm)), row.names = FALSE)

  # share of common variance carried by the general factor
  cat(sprintf("ECV (general factor share of common variance): %.3f\n", sum(gen^2) / sum(Lm^2)))

  # per specific factor: size, average loadings, and the strongest items
  cat("\nSpecific factors:\n")
  summ <- do.call(rbind, lapply(seq_len(K), function(k) {
    d <- tab[!is.na(tab$assigned_specific) & tab$assigned_specific == k, ]
    data.frame(factor = label(k), n_items = nrow(d),
               mean_general  = round(mean(abs(d$general_loading)), 3),
               mean_specific = round(mean(abs(d$specific_loading)), 3),
               n_specific_below_0.3 = sum(abs(d$specific_loading) < 0.3))
  }))
  print(summ, row.names = FALSE)
  cat("General-only items (no specific factor):", sum(is.na(spec)), "\n")

  for (k in seq_len(K)) {
    d <- tab[!is.na(tab$assigned_specific) & tab$assigned_specific == k, ]
    cat(sprintf("\n-- %s (S%d): %d items, strongest first --\n", label(k), k, nrow(d)))
    print(head(d[, c("item", "general_loading", "specific_loading")], 12), row.names = FALSE)
  }

  # ---- heatmap: items (rows) x factors (columns), split into two side-by-side panels ----
  # Item labels are coloured by the specific factor the item belongs to (grey = general factor only).
  fac_labels <- c("General", vapply(seq_len(K), label, ""))
  Lh <- Lm
  Lh[abs(Lh) < 1e-8] <- NA                          # loadings fixed at zero by design stay blank
  colnames(Lh) <- fac_labels
  item_order <- tab$item                            # grouped by specific factor, strongest first
  n_it <- length(item_order)
  half <- ceiling(n_it / 2)                         # first half of the list goes in the left panel

  # colours for the item labels: one per specific factor, grey for general-only items
  okabe <- c("#E69F00", "#009E73", "#0072B2", "#CC79A7", "#D55E00", "#56B4E9", "#F0E442", "#999999")
  grp_levels <- c(vapply(seq_len(K), label, ""), "General only")
  grp_cols   <- setNames(c(rep_len(okabe, K), "grey40"), grp_levels)
  grp <- vapply(tab$assigned_specific, function(k) if (is.na(k)) "General only" else label(k), "")
  lab_df <- data.frame(
    item   = tab$item,
    group  = factor(grp, levels = grp_levels),
    panel  = ifelse(seq_len(n_it) <= half, "left", "right"),
    item_f = factor(tab$item, levels = rev(item_order)),
    stringsAsFactors = FALSE
  )

  hm <- data.frame(
    item   = rep(item_order, times = ncol(Lh)),
    factor = rep(fac_labels, each = n_it),
    value  = as.vector(Lh[item_order, , drop = FALSE]),
    stringsAsFactors = FALSE
  )
  hm$panel  <- ifelse(match(hm$item, item_order) <= half, "left", "right")
  hm$item_f <- factor(hm$item, levels = rev(item_order))
  hm$factor <- factor(hm$factor, levels = fac_labels)
  lim <- max(abs(hm$value), na.rm = TRUE)

  p <- ggplot(hm, aes(factor, item_f, fill = value)) +
    geom_tile(color = "white", linewidth = 0.3) +
    geom_text(aes(label = ifelse(is.na(value), "", sprintf("%.2f", value))), size = 2.3) +
    # coloured item labels, drawn just left of the tiles (the normal axis labels are switched off)
    geom_text(data = lab_df, aes(x = 0.45, y = item_f, label = item, color = group),
              hjust = 1, size = 2.4, fontface = "bold", inherit.aes = FALSE) +
    scale_fill_gradient2(low = "#2166ac", mid = "white", high = "#b2182b", midpoint = 0,
                         limits = c(-lim, lim), na.value = "grey95", name = "Loading") +
    scale_color_manual(values = grp_cols, name = "Item belongs to", drop = FALSE) +
    guides(color = guide_legend(order = 1, override.aes = list(label = "Aa", size = 4))) +
    scale_x_discrete(position = "top") +
    coord_cartesian(clip = "off") +
    facet_wrap(~ panel, ncol = 2, scales = "free_y") +
    labs(x = NULL, y = NULL, title = sprintf("%s: standardized loadings", nm),
         subtitle = "Blank = fixed at zero by the bifactor structure. Label colour = the item's specific factor (grey = general only)") +
    theme_minimal(base_size = 9) +
    theme(panel.grid = element_blank(), strip.text = element_blank(),
          axis.text.y = element_blank(),
          panel.spacing.x = unit(2.4, "cm"),
          plot.margin = margin(8, 8, 8, 70))
  png_file <- file.path(OUT_DIR, sprintf("loadings_heatmap_%s.png", nm))
  ggsave(png_file, p, width = 13, height = max(6, 0.17 * half + 2.5), dpi = 200)
  cat("Saved heatmap:", png_file, "\n")
}
