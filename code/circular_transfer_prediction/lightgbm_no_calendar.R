# Native LightGBM ablation: excludes calendar_day but retains hour/day/month.
# Rscript lightgbm_no_calendar.R --folder features --output-dir results
# Keep all scripts together; shared native LightGBM mechanics are sourced below.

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
NAME <- "lightgbm_no_calendar"
GRID <- list(list(num_leaves = 31L), list(num_leaves = 63L))
DEFAULT_CONFIG <- list(num_leaves = 31L)

fit_predict <- function(train, test, config = DEFAULT_CONFIG, save_target = NULL,
                        threads = THREADS, seed = SEED) {
  params <- list(boosting = "gbdt", learning_rate = 0.055,
                 num_leaves = as.integer(config$num_leaves), min_data_in_leaf = 80L,
                 lambda_l2 = 3, feature_fraction = 0.9, bagging_fraction = 1, bagging_freq = 0L)
  fit_lightgbm_native(train, test, params, 400L, setdiff(FEATURES, "calendar_day"),
                     CODES[1:2], "lightgbm_no_calendar", config,
                     "LightGBM native R; absolute calendar day excluded",
                     save_target, threads, seed)
}

if (sys.nframe() == 0L) {
  source(file.path(.ice_dir, "compare_models.R"), local = TRUE)
  model_cli(NAME, GRID, DEFAULT_CONFIG, fit_predict)
}

