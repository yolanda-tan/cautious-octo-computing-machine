il <- readRDS("fa/item_lists.rds")

for (nm in names(il)) {
  cat("\n=== ", nm, " ===\n", sep = "")
  val <- il[[nm]]
  if (is.list(val)) {
    str(val)
  } else if (length(val) == 0) {
    cat("<empty>\n")
  } else if (!is.null(names(val))) {
    print(val)
  } else {
    cat(paste(val, collapse = ", "), "\n")
  }
}
