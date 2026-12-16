res <- readRDS("model_output/cv_results.rds")
slowest_h <- max(res$minutes_total) / 60      # slowest fold x model, fit + scoring
slowest_h * 1.25 * 1.5                        

# 1.25 = 5/5 folds instead of 4/5 folds
# 1.5 = buffer time
