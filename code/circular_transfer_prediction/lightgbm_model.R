# Native LightGBM R classifier, including absolute calendar day.
# Rscript lightgbm_model.R --folder features --output-dir results
# Core settings preserve the earlier model design. This is a new native R fit.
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


NAME <- "lightgbm"
GRID <- list(list(num_leaves = 31L), list(num_leaves = 95L))
DEFAULT_CONFIG <- list(num_leaves = 31L)

fit_lightgbm_native <- function(train, test, params, nrounds, feature_names,
                                categorical_columns, family, config, implementation,
                                save_target, threads, seed) {
  require_packages("lightgbm")
  a <- as.matrix(train[feature_names])
  b <- as.matrix(test[feature_names])
  storage.mode(a) <- storage.mode(b) <- "double"
  categories <- list()
  for (column in categorical_columns) {
    categories[[column]] <- sort(unique(as.character(train[[column]])), method = "radix")
    a <- cbind(a, match(as.character(train[[column]]), categories[[column]]) - 1L)
    b <- cbind(b, match(as.character(test[[column]]), categories[[column]]) - 1L)
    colnames(a)[ncol(a)] <- colnames(b)[ncol(b)] <- column
  }
  # Only the training vocabulary is used. Unseen LightGBM categories become NA.
  dataset <- lightgbm::lgb.Dataset(data = a, label = as.integer(train$direct_return),
                                  categorical_feature = if (length(categorical_columns)) categorical_columns else NULL)
  params$objective <- "binary"
  params$metric <- "binary_logloss"
  params$seed <- as.integer(seed)
  params$num_threads <- as.integer(threads)
  params$deterministic <- TRUE
  params$force_col_wise <- TRUE
  params$verbosity <- -1L
  started <- proc.time()[["elapsed"]]
  model <- lightgbm::lgb.train(params = params, data = dataset,
                             nrounds = as.integer(nrounds), verbose = -1L,
                             serializable = TRUE)
  probability <- clip_prob(as.numeric(predict(model, b)))
  elapsed <- proc.time()[["elapsed"]] - started
  model_files <- character()
  if (!is.null(save_target)) {
    dir.create(dirname(save_target), recursive = TRUE, showWarnings = FALSE)
    model_files <- c(paste0(save_target, ".txt"), paste0(save_target, "_preprocessing.rds"))
    lightgbm::lgb.save(model, model_files[1L])
    saveRDS(list(family = family, config = config, params = params, nrounds = nrounds,
                 feature_names = feature_names, categorical_columns = categorical_columns,
                 categories = categories, implementation = implementation,
                 model_file = basename(model_files[1L])), model_files[2L], version = 3)
  }
  list(predictions = probability, fit_seconds = elapsed, fitted_rows = nrow(train),
       implementation = implementation, model_files = model_files)
}

fit_predict <- function(train, test, config = DEFAULT_CONFIG, save_target = NULL,
                        threads = THREADS, seed = SEED) {
  params <- list(boosting = "gbdt", learning_rate = 0.055,
                 num_leaves = as.integer(config$num_leaves), min_data_in_leaf = 80L,
                 lambda_l2 = 3, feature_fraction = 0.9, bagging_fraction = 1, bagging_freq = 0L)
  fit_lightgbm_native(train, test, params, 400L, FEATURES, CODES[1:2], "lightgbm",
                     config, "LightGBM native R; absolute calendar day included",
                     save_target, threads, seed)
}

if (sys.nframe() == 0L) {
  source(file.path(.ice_dir, "compare_models.R"), local = TRUE)
  model_cli(NAME, GRID, DEFAULT_CONFIG, fit_predict)
}

