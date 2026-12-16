library(mirt)
library(ggmirt)
library(psych)
library(tidyverse)
library(caret)
library(skimr)
library(dplyr)
library(rsample)
library(corrplot)

dir.create("output", showWarnings = FALSE)

# TODO: add non cognitive item columns
non_items <- c(<HERE>, "group_strat", "age_bin", "edu_bin")

# the dataset is passed in, so functions don't depend on a global called `data`
get_irt_data <- function(d, ids) {
  d %>%
    # TODO: add id column name here
    filter(<HERE> %in% ids) %>%
    select(-any_of(non_items)) %>%
    as.data.frame()
}

make_item_types <- function(d) {
  n_cat <- sapply(d, function(x) n_distinct(x, na.rm = TRUE))
  ifelse(n_cat == 2, "2PL", "graded")
}
