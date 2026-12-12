# Numeric-only histogram gradient boosting with native LightGBM R.
# Rscript histogram_gradient_boosting.R --folder features --output-dir results
# This is an explicitly labelled R analogue of sklearn HistGradientBoosting,
# not an exact port of that estimator. Preserves its predictor set and design
# settings: 180 rounds, learning rate .09, 24 leaves, leaf minimum 50, L2=2.
# It must be evaluated anew. It does not inherit the old model's validation.
# https://scikit-learn.org/1.7/modules/generated/sklearn.ensemble.HistGradientBoostingClassifier.html
# https://lightgbm.readthedocs.io/en/v4.6.0/R/reference/lgb.train.html

.ice_dir <- local({
  found <- vapply(sys.frames(), function(e) {
    if (is.null(e$ofile)) "" else as.character(e$ofile)[1L]
  }, character(1L))
  found <- found[nzchar(found)]
  if (length(found)) dirname(normalizePath(tail(found, 1L), mustWork = FALSE)) else {
    arg <- grep("^--file=", commandArgs(FALSE), value = TRUE)
    if (length(arg)) dirname(normalizePath(sub("^--file=", "", arg[1L]), mustWork = FALSE)) else getwd()
  }
})
if (!exists("load_stage", mode = "function", inherits = TRUE))
  source(file.path(.ice_dir, "load_data.R"), local = TRUE)


source(file.path(.ice_dir, "lightgbm_model.R"), local = TRUE)
NAME <- "hist_gradient_boost"
GRID <- list(list(max_leaf_nodes = 24L))
DEFAULT_CONFIG <- list(max_leaf_nodes = 24L)

fit_predict <- function(train, test, config = DEFAULT_CONFIG, save_target = NULL,
                        threads = THREADS, seed = SEED) {
  params <- list(boosting = "gbdt", learning_rate = 0.09,
                 num_leaves = as.integer(config$max_leaf_nodes), min_data_in_leaf = 50L,
                 lambda_l2 = 2, max_bin = 255L, feature_fraction = 1,
                 bagging_fraction = 1, bagging_freq = 0L)
  fit_lightgbm_native(train, test, params, 180L, FEATURES, character(),
                     "hist_gradient_boost", config,
                     "LightGBM numeric-only histogram booster; analogue, not sklearn HistGradientBoosting",
                     save_target, threads, seed)
}

if (sys.nframe() == 0L) {
  source(file.path(.ice_dir, "compare_models.R"), local = TRUE)
  model_cli(NAME, GRID, DEFAULT_CONFIG, fit_predict)
}

