.libPaths(c("/home/username/R/x86_64-pc-linux-gnu-library/4.5", .libPaths()))
options(mc.cores = as.integer(Sys.getenv("SLURM_CPUS_PER_TASK", "1")))

source("00_setup.R")
data_binned <- readRDS("output/data_binned.rds")
train_people <- readRDS("output/split.rds")$train_people
plot_output <- "./fa"

# TODO: change subject id
id <- "<SUBJECT ID>"

# ---- make efa subsample of people ----
n_efa_people <- 10000
set.seed(2)
efa_ids  <- sample(train_people[[id]], min(n_efa_people, nrow(train_people)))
efa_data <- get_irt_data(data_binned, efa_ids)
dim(efa_data)
item_vector <- make_item_types(efa_data) # check 2pl and graded counts
print(table(item_vector))


# ---- extra checks ----
cog_data <- get_irt_data(data_binned, train_people[[id]])

round(sort(colMeans(!is.na(cog_data))), 2)[1:15] # % people with item

obs <- 1* !is.na(as.matrix(cog_data)) # for each pair, how many people have both items?
pair_n <- crossprod(obs)
min(pair_n) # >0 is good (checks for disjoint pairs)
sum(pair_n[upper.tri(pair_n)] == 0) # item pairs nonexistent
sum(pair_n[upper.tri(pair_n)] < 200) # item pairs small

thr <- 200
adj <- pair_n >= thr
diag(adj) <- FALSE

partners <- rowSums(adj) # partners/item: how many items it overlaps with
sort(partners)[1:20] # items with worst partners

comp <- rep(NA_integer_, ncol(adj)); k <- 0 # connected components
for (s in seq_len(ncol(adj))) if (is.na(comp[s])) {
  k <- k + 1; queue <- s; comp[s] <- k
  while (length(queue)) {
    v <- queue[1]; queue <- queue [-1]
    nb <- which(adj[v, ] & is.na(comp))
    comp[nb] <- k; queue <- c(queue, nb)
  }
}
table(comp) # 1 <total # of items> is good! (means 1 component for the items)


item_names      <- colnames(cog_data)
zero_pair_idx   <- which(pair_n == 0 & row(pair_n) < col(pair_n), arr.ind = TRUE)
items_zero_pair <- unique(item_names[c(zero_pair_idx[, 1], zero_pair_idx[, 2])])
fewest_partners <- sort(setNames(partners, item_names))[1:15]
off_component   <- item_names[comp != 1]

# ---- add rare test data ----
resp_n     <- colSums(!is.na(efa_data))
rare_items <- names(resp_n)[resp_n < 1000] # change threshold as needed
rare_items

extra_ids <- data_binned %>%
  filter(.data[[id]] %in% train_people[[id]], !.data[[id]] %in% efa_ids) %>%
  filter(if_any(all_of(rare_items), ~ !is.na(.x))) %>%
  distinct(.data[[id]]) %>%
  slice_sample(n = 5000) %>%
  pull(.data[[id]])

efa_ids  <- c(efa_ids, extra_ids)
efa_data <- get_irt_data(data_binned, efa_ids)

n_cat <- sapply(efa_data, function(x) length(unique(na.omit(x))))
poly_idx <- which(n_cat >= 3 & n_cat <= 8)

rng <- sapply(efa_data[, poly_idx], function(x) range(x, na.rm = TRUE))
rng
range(rng)
diff(range(rng)) + 1

efa_data <- as.data.frame(efa_data)
table(sapply(efa_data, class))
efa_data[] <- lapply(efa_data, as.numeric)  

# ---- find dense subset ----
pairN <- crossprod(!is.na(as.matrix(efa_data)))

# greedy: drop the item with the most sparse pairs until all pairs have n >= 100
keep <- seq_len(ncol(efa_data))
thr <- 100
repeat {
  sub <- pairN[keep, keep]
  bad <- rowSums(sub < thr)
  if (max(bad) == 0) break
  keep <- keep[-which.max(bad)]
}
length(keep)      # how many items survive
names(efa_data)[keep]


item_lists <- list(
  kept_dense      = names(efa_data)[keep], 
  dropped_dense   = setdiff(names(efa_data), names(efa_data)[keep]),
  rare_items      = rare_items,
  poly_items      = names(efa_data)[poly_idx],
  items_by_type   = split(names(item_vector), item_vector), 
  items_zero_pair = items_zero_pair,
  fewest_partners = fewest_partners,
  off_component   = off_component
)
saveRDS(item_lists, file.path(plot_output, "item_lists.rds"))

# kept_dense = remaining after sparse pair clear
# dropped_dense = pruned because too many sparse pairs
# rare_items = <1000 non missing responses
# poly_items = polytomous items
# items_by_type = graded vs polytomous
# items_zero_pair = items with no pairs
# fewest_partners = items that have the fewest partners
# off_component = is it a connected network? (if yes, is character(0))


# stop("bababooey")

# ---- scree plot ----
sub_data <- efa_data[, keep]
n_cat <- sapply(sub_data, function(x) length(unique(na.omit(x)))) # recompute categories
dich_idx <- which(n_cat == 2)
poly_idx <- which(n_cat >= 3 & n_cat <= 8)
cont_idx <- which(n_cat >= 9)

diff(range(sapply(sub_data[, poly_idx], range, na.rm = TRUE))) + 1  # should be <= 8
sub_rec <- as.data.frame(lapply(sub_data, function(x) as.integer(factor(x))))

R_all <- polychoric(sub_rec,
                    max.cat = 13,
                    global = FALSE,
                    smooth = FALSE)
R <- R_all$rho

# checks
any(is.na(R))                  # should be FALSE
ev <- eigen(R)$values
min(ev)           # should be > 0 (if smoothed, it will be tiny but positive)
min(pairN[keep, keep])         # smallest pairwise N

pdf(file.path(plot_output, "screeplot.pdf"), width = 7, height = 5)
R <- cor.smooth(R)


# drop the badly loaded items (from 04)
# DROP_ITEMS <- c("UDSVERFNB", "UDSVERLRB", "UDSVERLNB", "UDSVERNFB")        # <- the column names you want to drop

# absent <- setdiff(DROP_ITEMS, rownames(R))
# if (length(absent)) message("Not in R (already absent): ", paste(absent, collapse = ", "))

# keep2 <- setdiff(rownames(R), DROP_ITEMS)
# R     <- R[keep2, keep2]                 # a subset of a polychoric matrix is exactly the matrix for those items
# keep  <- keep2                           # so the saved `keep` matches R
# N_use <- median(pairN[keep2, keep2][upper.tri(pairN[keep2, keep2])])


saveRDS(R, "./output/R_smoothed.rds")
scree(R, pc = FALSE) # scree
dev.off()

pdf(file.path(plot_output, "fa_parallelplot.pdf"), width = 7,	height = 5)
N_use <- median(pairN[keep, keep][upper.tri(pairN[keep, keep])]) # parallel analysis
saveRDS(N_use, "./output/N_use.rds")
fa.parallel(R, n.obs = N_use, fa = "fa")
dev.off()

round(ev[1:10], 2)

k <- 1
fa(R, nfactors = k, n.obs = N_use, fm = "minres", rotate = "oblimin")


fits <- lapply(2:6, function(k) fa(R, nfactors = k, n.obs = N_use,
                                   fm = "minres", rotate = "oblimin"))
sapply(fits, function(f) c(RMSR = f$rms, TLI = f$TLI, BIC = f$BIC))

print(fits[[4]]$loadings, cutoff = 0.3, sort = TRUE)   # try k = 3 to 5

# how much of the common variance does the general factor carry?
omega(R, nfactors = 5, n.obs = N_use)   # look at omega_h and ECV


###############################################################################
# make graph + diagrams
###############################################################################
# ---- settings you can tweak -------------------------------------------------
spec_cut  <- 0.30  # a group loading must reach this to count as "specific"
show_cut  <- 0.20  # loadings below this are left blank inside the tiles
tile_txt  <- 2.0   # number size inside tiles
item_txt  <- 6     # item-name font size (points)

# Readable names for the group factors, in the order F1*..F5*.
# CHECK these against your own output (they match what I read from your table).
group_labels <- c("F1*",
                  "F2*",
                  "F3*",
                  "F4*",
                  "F5*")

# ---- 1. run omega without drawing -------------------------------------------
om <- omega(R, nfactors = 5, n.obs = N_use, plot = FALSE)
sl <- as.data.frame(om$schmid$sl)

grp_cols <- grep("^F[0-9]+\\*$", names(sl), value = TRUE)
if (length(group_labels) != length(grp_cols)) group_labels <- grp_cols

L <- sl[, c("g", grp_cols)]
names(L) <- c("g", group_labels)
L$item <- rownames(sl)

# ---- 2. assign each item to its strongest group factor (or "g only") --------
grp_mat <- as.matrix(sl[, grp_cols])
best    <- apply(abs(grp_mat), 1, which.max)
best_ld <- apply(abs(grp_mat), 1, max)

L$assigned <- ifelse(best_ld >= spec_cut, group_labels[best], "g only")
L$assigned <- factor(L$assigned, levels = c("g only", group_labels))

# order: g-only items first, then each group's items, strongest g first
L <- L %>% arrange(assigned, desc(g))
L$item <- factor(L$item, levels = L$item)

# split into two halves so the panels sit side by side
L$half <- ifelse(as.integer(L$item) <= ceiling(nrow(L) / 2), "Part 1", "Part 2")

# ---- 3. long format for plotting --------------------------------------------
long <- L %>%
  pivot_longer(cols = all_of(c("g", group_labels)),
               names_to = "factor", values_to = "loading") %>%
  mutate(factor = factor(factor, levels = c("g", group_labels)),
         label  = ifelse(abs(loading) >= show_cut,
                         sub("^(-?)0\\.", "\\1.", sprintf("%.2f", loading)),
                         ""))

# ---- 4. heatmap -------------------------------------------------------------
p <- ggplot(long, aes(x = factor, y = item, fill = loading)) +
  geom_tile(color = "white", linewidth = 0.2) +
  geom_text(aes(label = label), size = tile_txt) +
  scale_fill_gradient2(low = "#2c7bb6", mid = "white", high = "#d7191c",
                       midpoint = 0, limits = c(-1, 1), name = "Loading") +
  scale_y_discrete(limits = rev) +
  facet_wrap(~ half, ncol = 2, scales = "free_y") +
  labs(x = NULL, y = NULL) +
  theme_minimal(base_size = 9) +
  theme(axis.text.y  = element_text(size = item_txt),
        axis.text.x  = element_text(angle = 45, hjust = 1, size = 7),
        panel.grid   = element_blank(),
        strip.text   = element_blank())
pdf(file.path(plot_output, "5-sl_heatmap.pdf"), width = 12, height = 10)
print(p)
dev.off()

# ---- 5. table you can share / use for item-to-factor assignment -------------
out <- L %>% select(item, assigned, everything(), -half)
write.csv(out, file.path(plot_output, "5-sl_loadings.csv"), row.names = FALSE)

# ---- 6. omega diagram: tall page + small text + hide small loadings ---------
# More page height = more room between the 89 items, so labels stop overlapping.
# If your psych version complains about an unused argument, delete that argument.
pdf(file.path(plot_output, "5-omega_diagram.pdf"), width = 14, height = 30)
omega.diagram(om, sl = TRUE, sort = TRUE, cut = 0.3,
              cex = 0.5, rsize = 0.1, e.size = 0.05, digits = 2, main = "")
dev.off()
