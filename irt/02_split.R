source("00_setup.R")
data_binned <- readRDS("output/data_binned.rds")

# TODO: update variables
id <- "<SUBJECT ID>"
visit <- "<VISIT"
age <- "<AGE>"
edu <- "<EDUCATION>"

# one row per person (first visit) for the stratification variables
people <- data_binned %>%
  # TODO: update stratification variables
  group_by(.data[[id]]) %>% 
  slice_min(.data[[visit]], n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  mutate(
    # TODO: add/update stratification variables
    age_bin = ntile(.data[[age]], 3),
    edu_bin = ntile(.data[[edu]], 2),
    # TODO: add any other strat variables in line below (ex: sex, study phase, etc)
    group_strat = interaction(age_bin, edu_bin, drop = TRUE)
  ) %>%
  select(all_of(id), group_strat)

# take gander at groups + size
stopifnot(!anyDuplicated(people[[id]]))
cat("people:", nrow(people), " groups:", n_distinct(people$group_strat), 
    " any NA group:", anyNA(people$group_strat), 10)
print(head(sort(table(people$group_strat)), 10))

set.seed(42)

# 80/20 split
people <- people %>%
  group_by(group_strat) %>%
  mutate(set = if_else(row_number() %in% sample(n(), size = round(0.2 * n())), 
         "verify", "train")) %>%
  ungroup()
verify_people <- people %>% filter(set == "verify")

# assign 5 folds
train_people <- people%>%
  filter(set == "train") %>%
  group_by(group_strat) %>%
  mutate(fold = {
    v <- rep_len(sample(1:5), n()) # cycle randomly 1-5
    v[sample.int(n())] # shuffle who gets label
  }) %>%
  ungroup()


# sanity checks
stopifnot(length(intersect(train_people[[id]], verify_people[[id]])) == 0) # stop if person in both train & verify
print(table(train_people$fold)) # 5 similar sizes
print(table(verify_people$group_strat) |> length()) # groups present in verify
cat("largest train-vs-verify difference in group share:", 
    max(abs(prop.table(table(train_people$group_strat)) - 
            prop.table(table(verify_people$group_strat)))), "\n") # should be small (under e-04)

saveRDS(list(train_people = train_people,
             verify_people = verify_people),
        "output/split.rds")

