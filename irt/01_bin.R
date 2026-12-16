source("00_setup.R") # make sure this is run!!!

# TODO: path to preprocessed data
data <- read.csv("")

data_binned <- data %>%
  mutate(
  # TODO: add r code from rbins.txt file
  <HERE>
  ) %>% 
  # TODO: add list of item columns to be dropped
  select(-c("<HERE>"))

# progress check: which item columns still have too many (or too few) categories?
n_cat <- sapply(select(data_binned, -any_of(non_items)), n_distinct, na.rm = TRUE)
print(head(sort(n_cat, decreasing = TRUE), 10))
too_many <- names(n_cat)[n_cat > 9]
too_few  <- names(n_cat)[n_cat < 2]
if (length(too_many)) message("Not yet binned (>9 categories): ", paste(too_many, collapse = ", "))
if (length(too_few))  message("Fewer than 2 categories: ", paste(too_few, collapse = ", "))

saveRDS(data_binned, "output/data_binned.rds")
0
