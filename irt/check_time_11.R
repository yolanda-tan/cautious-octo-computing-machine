
res <- readRDS("model_output/cv_results.rds")
max(res$minutes_total - res$minutes_fit) * 6.2 * 1.5 / 60     

# time in hours; ~217k rows vs a ~35k fold
# (217/35) * 1.5 safety margin
