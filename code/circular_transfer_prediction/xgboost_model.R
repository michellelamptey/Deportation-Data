# Native XGBoost R classifier with CPU histogram trees.
# Rscript xgboost_model.R --folder features --output-dir results
# Preserves the numeric predictor set, 350 rounds, depth 5 and archived design.
# Native R/core versions can change predictions: record and validate the new fit.
# https://xgboost.readthedocs.io/en/stable/R-package/xgboost_introduction.html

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


NAME <- "xgboost"
GRID <- list(list(max_depth = 5L), list(max_depth = 8L))
DEFAULT_CONFIG <- list(max_depth = 5L)

fit_predict <- function(train, test, config = DEFAULT_CONFIG, save_target = NULL,
                        threads = THREADS, seed = SEED) {
  require_packages("xgboost")
  a <- as.matrix(train[FEATURES])
  b <- as.matrix(test[FEATURES])
  storage.mode(a) <- storage.mode(b) <- "double"
  dtrain <- xgboost::xgb.DMatrix(a, label = as.integer(train$direct_return),
                                missing = NA_real_, nthread = as.integer(threads))
  dtest <- xgboost::xgb.DMatrix(b, missing = NA_real_, nthread = as.integer(threads))
  params <- list(objective = "binary:logistic", eval_metric = "logloss",
                 eta = 0.065, max_depth = as.integer(config$max_depth),
                 min_child_weight = 15, lambda = 3, subsample = 0.88,
                 colsample_bytree = 0.9, tree_method = "hist",
                 nthread = as.integer(threads), seed = as.integer(seed))
  started <- proc.time()[["elapsed"]]
  model <- xgboost::xgb.train(params = params, data = dtrain, nrounds = 350L, verbose = 0L)
  probability <- clip_prob(as.numeric(predict(model, dtest)))
  elapsed <- proc.time()[["elapsed"]] - started
  model_files <- character()
  if (!is.null(save_target)) {
    dir.create(dirname(save_target), recursive = TRUE, showWarnings = FALSE)
    model_files <- c(paste0(save_target, ".ubj"), paste0(save_target, "_preprocessing.rds"))
    xgboost::xgb.save(model, model_files[1L])
    saveRDS(list(family = NAME, features = FEATURES, config = config, params = params,
                 nrounds = 350L, model_file = basename(model_files[1L]),
                 implementation = "XGBoost native R refit"), model_files[2L], version = 3)
  }
  list(predictions = probability, fit_seconds = elapsed, fitted_rows = nrow(train),
       implementation = "XGBoost native R; CPU histogram trees", model_files = model_files)
}

if (sys.nframe() == 0L) {
  source(file.path(.ice_dir, "compare_models.R"), local = TRUE)
  model_cli(NAME, GRID, DEFAULT_CONFIG, fit_predict)
}

