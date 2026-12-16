# rerun with hopefully correct amount of factors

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

R <- cor.smooth(R)


# drop the badly loaded items (from 04)
# DROP_ITEMS <- c("UDSVERFNB", "UDSVERLRB", "UDSVERLNB", "UDSVERNFB")        # <- the column names you want to drop

# absent <- setdiff(DROP_ITEMS, rownames(R))
# if (length(absent)) {
#   message("Not in R (already absent): ", paste(absent, collapse = ","))
# }

# keep2 <- setdiff(rownames(R), DROP_ITEMS)
# R     <- R[keep2, keep2]                 # a subset of a polychoric matrix is exactly >
# keep  <- keep2                           # so the saved `keep` matches R
# N_use <- median(pairN[keep2, keep2][upper.tri(pairN[keep2, keep2])])


scree(R, pc = FALSE) # scree
N_use <- median(pairN[keep, keep][upper.tri(pairN[keep, keep])]) # parallel analysis
fa.parallel(R, n.obs = N_use, fa = "fa")
round(ev[1:10], 2)


fa(R, nfactors = k, n.obs = N_use, fm = "minres", rotate = "oblimin")

fits <- lapply(2:5, function(k) fa(R, nfactors = k, n.obs = N_use,
                                   fm = "minres", rotate = "oblimin"))
sapply(fits, function(f) c(RMSR = f$rms, TLI = f$TLI, BIC = f$BIC))

print(fits[[3]]$loadings, cutoff = 0.3, sort = TRUE)   # fits[[3]] = 4 factors

# how much of the common variance does the general factor carry?
omega(R, nfactors = 4, n.obs = N_use)   # look at omega_h and ECV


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
                  "F4*")

# TODO: models to test. refer to template on github

# saving: 
# R = polychoric, N_use = pairwise N, keep = retained items, 
# fits = factor analysis results, pairN = pairwise sample sizes
# Open a high-resolution PDF device

pdf(file.path(plot_output, "polychoric_matrix.pdf"), width = 18, height = 18)

# plot correlation matrix?
corrplot(R, 
         method = "color", # Color intensity represents correlation strength
         type = "full", # Show only the upper triangle
         order = "hclust", # Reorder variables using hierarchical clustering
         tl.col = "black", # Text label color
         tl.cex = 0.5, # label size
         addCoef.col = "black", # Add correlation coefficients (optional for large matrices)
         number.cex = 0.4, # Font size for coefficients
         diag = FALSE) # Hide diagonal 1s

dev.off()
