dat <- readRDS("output/cv_dat.rds")
s   <- readRDS("output/cv_setup.rds")
ncat <- function(d) sapply(d, function(x) length(unique(na.omit(x))))
for (f in 1:5) {
  tr <- dat[s$folds != f, ]; te <- dat[s$folds == f, ]
  bad <- names(dat)[ncat(te) < ncat(tr)]
  cat("fold", f, ":", if (length(bad)) paste(bad, collapse = ", ") else "none", "\n")
}

tr  <- readRDS("output/cv_dat.rds"); tst <- readRDS("output/test_dat.rds")$dat
n_tr <- sapply(tr,  function(x) length(unique(na.omit(x))))
n_te <- sapply(tst, function(x) length(unique(na.omit(x))))
bad  <- names(n_tr)[n_tr != n_te]
bad
sapply(bad, function(it) table(factor(tst[[it]], levels = 0:(n_tr[it] - 1))), simplify = FALSE)

