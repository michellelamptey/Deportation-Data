# One fresh R session per prediction question keeps memory use bounded.
source("code/full/initialize_analysis.R")
source("code/full/define_prediction_cohorts.R")
source("code/full/build_time_ordered_predictors.R")
source("code/full/load_prediction_methods.R")
source("code/full/compare_validation_and_test_scores.R")
output_dir <- "outputs/full"
target <- commandArgs(trailingOnly=TRUE)[1]
stopifnot(target %in% c("start","all_codes","direct","repeat_any","supplied","supplied_features","center_start"))
# Use all eligible records. Limit the tree depth and fix one minimum node
# size for each forest at this scale. Keep two penalties and boosting depths.
candidates <- filter(candidates,!candidate %in% c(8L,10L))
input_hashes <- read_csv("outputs/full/inputs.csv",show_col_types=FALSE)
log_step("Preparing ",target)
cohorts <- load_cohorts(target)
results <- compare_models(cohorts,target,output_dir,input_hashes)
iwalk(results, ~write_csv(.x,file.path(output_dir,paste0(target,"_",.y,".csv"))))
print(results$test,width=Inf)
log_step("Saved and checked ",target)
