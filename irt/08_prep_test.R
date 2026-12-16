# =====================================================================
# 08_prep_test.R
# Builds the 20% test set with EXACTLY the same item coding as the training data.
# collapse_sparse() decided, from TRAINING counts, which raw categories get merged.
# The test data must reuse that mapping, never re-derive it from the test data.
# Run locally (needs data_binned.rds, split.rds, cv_setup.rds, cv_dat.rds).
# Output: output/test_dat.rds  list(dat = coded test items, ids = NACCID per row)
# =====================================================================
library(dplyr)

setup <- readRDS("output/cv_setup.rds")
dat   <- readRDS("output/cv_dat.rds")          # collapsed TRAINING items (saveRDS(dat, ...))
items <- setup$items

# TODO: subject id column name 
id <- "<SUBJECT ID>"

# TODO: non cognitive items (including any stratification variables)
non_items  <- c(<SUBJECT ID>, <VISIT CODE>, <AGE>, <EDUCATION>, "group_strat", "age_bin", "edu_bin")  # as in the setup script

data_binned <- readRDS("output/data_binned.rds")
split_obj   <- readRDS("output/split.rds")
print(names(split_obj))                         # the elements stored in split.rds
split_all   <- split_obj$train_people           # subject id, group_strat, set, fold

# the 20% test people are stored as split_obj$verify_people
if (is.null(split_obj$verify_people))
  stop("No verify_people in split.rds. Elements are: ", paste(names(split_obj), collapse = ", "))
vp       <- split_obj$verify_people
test_ids <- if (is.data.frame(vp)) vp[[id]] else vp      # works for a table or a plain ID vector
test_ids <- unique(test_ids)
if (length(test_ids) == 0) stop("verify_people is empty")
cat("Test people:", length(test_ids), "\n")

# ---- rebuild the RAW training table, same code and row order as the setup script ----
train_people <- split_all[split_all$set == "train", ]
train_raw <- data_binned %>%
  filter(.data[[id]] %in% train_people[[id]]) %>%
  select(-any_of(setdiff(non_items, id))) %>%
  as.data.frame()
train_raw <- merge(train_raw, split_all[, c(id, "fold")], by = id)
stopifnot(identical(train_raw[[id]], setup$ids),     # same rows, same order as dat
          nrow(train_raw) == nrow(dat),
          !any(test_ids %in% train_raw[[id]]))        # no person in both sets

# ---- learn raw value -> code mapping for every item from the training data ----
build_map <- function(raw, code) {
  m <- data.frame(raw = as.character(raw), code = as.integer(code), stringsAsFactors = FALSE)
  m <- unique(m[!is.na(m$raw) & !is.na(m$code), ])
  stopifnot(!anyDuplicated(m$raw))               # every raw value must map to exactly one code
  m
}
maps <- setNames(lapply(items, function(it) build_map(train_raw[[it]], dat[[it]])), items)

apply_map <- function(raw, m) m$code[match(as.character(raw), m$raw)]

# check: applying the mapping to the training data reproduces dat exactly
chk <- sapply(items, function(it)
  identical(as.integer(apply_map(train_raw[[it]], maps[[it]])), as.integer(dat[[it]])))
if (!all(chk)) stop("Mapping does not reproduce the training coding for: ", paste(items[!chk], collapse = ", "))

# ---- code the test set ----
test_raw <- data_binned %>%
  filter(.data[[id]] %in% test_ids) %>%
  select(any_of(c(id, items))) %>%
  as.data.frame()
missing_items <- setdiff(items, names(test_raw))
if (length(missing_items)) stop("Items missing from the test data: ", paste(missing_items, collapse = ", "))

test_dat <- as.data.frame(lapply(items, function(it) apply_map(test_raw[[it]], maps[[it]])))
names(test_dat) <- items

# categories seen in test but never in training become NA (treated as missing)
unseen <- sapply(items, function(it) sum(!is.na(test_raw[[it]]) & is.na(test_dat[[it]])))
cat("Test rows:", nrow(test_dat), "| people:", length(unique(test_raw[[id]])), "\n")
cat("Items with responses in categories unseen in training (these become missing):\n")
print(unseen[unseen > 0])

# categories present in training but absent from the test set (can break the fixed-parameter likelihood)
n_tr <- sapply(dat,      function(x) length(unique(na.omit(x))))
n_te <- sapply(test_dat, function(x) length(unique(na.omit(x))))
cat("Items missing a category in the test set:\n"); print(names(n_te)[n_te < n_tr])

saveRDS(list(dat = test_dat, ids = test_raw[[id]]), "output/test_dat.rds")
