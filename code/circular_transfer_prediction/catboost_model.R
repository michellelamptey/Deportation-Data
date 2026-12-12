# Native CatBoost R classifier; categorical columns are factors, not text.
# Rscript catboost_model.R --folder features --output-dir results
# Installation: https://catboost.ai/docs/en/installation/r-installation-binary-installation
# Official Windows x86_64 example:
# install.packages("remotes")
# remotes::install_url("https://github.com/catboost/catboost/releases/download/v1.2.10/catboost-R-windows-x86_64-1.2.10.tgz")
# Use the official OS/architecture-matched binary for Linux/macOS.
# Native R API only. Preserve row order, has_time=TRUE, 280 rounds and depth 8.
# R fits are not the earlier fitted model and require fresh assessment.
# https://catboost.ai/docs/en/concepts/r-reference_catboost-load_pool
# https://catboost.ai/docs/en/concepts/r-reference_catboost-predict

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


NAME <- "catboost"
GRID <- list(list(depth = 6L), list(depth = 8L))
DEFAULT_CONFIG <- list(depth = 8L)

fit_predict <- function(train, test, config = DEFAULT_CONFIG, save_target = NULL,
                        threads = THREADS, seed = SEED) {
  if (!requireNamespace("catboost", quietly = TRUE))
    stop("Install the native CatBoost R package using the official instructions at https://catboost.ai/docs/en/installation/r-installation-binary-installation")
  a <- as.data.frame(train[c(FEATURES, CODES)])
  b <- as.data.frame(test[c(FEATURES, CODES)])
  for (column in FEATURES) {
    a[[column]] <- as.numeric(a[[column]])
    b[[column]] <- as.numeric(b[[column]])
  }
  # The R binding hashes factor label strings. Independent test factor levels
  # retain unseen strings; restricting them to training levels would create NA.
  for (column in CODES) {
    a[[column]] <- factor(as.character(a[[column]]))
    b[[column]] <- factor(as.character(b[[column]]))
  }
  pool_train <- catboost::catboost.load_pool(data = a, label = as.integer(train$direct_return))
  pool_test <- catboost::catboost.load_pool(data = b)
  params <- list(loss_function = "Logloss", iterations = 280L,
                 depth = as.integer(config$depth), learning_rate = 0.09, l2_leaf_reg = 6,
                 thread_count = as.integer(threads), random_seed = as.integer(seed),
                 has_time = TRUE, max_ctr_complexity = 1L, allow_writing_files = FALSE,
                 logging_level = "Silent", task_type = "CPU")
  started <- proc.time()[["elapsed"]]
  model <- catboost::catboost.train(pool_train, params = params)
  probability <- clip_prob(as.numeric(catboost::catboost.predict(
    model, pool_test, prediction_type = "Probability", thread_count = as.integer(threads))))
  elapsed <- proc.time()[["elapsed"]] - started
  model_files <- character()
  if (!is.null(save_target)) {
    dir.create(dirname(save_target), recursive = TRUE, showWarnings = FALSE)
    model_files <- c(paste0(save_target, ".cbm"), paste0(save_target, "_preprocessing.rds"))
    catboost::catboost.save_model(model, model_files[1L])
    saveRDS(list(family = NAME, features = FEATURES, categorical = CODES,
                 config = config, params = params, category_encoding = "factor label hashing",
                 model_file = basename(model_files[1L]), implementation = "CatBoost native R refit"),
            model_files[2L], version = 3)
  }
  list(predictions = probability, fit_seconds = elapsed, fitted_rows = nrow(train),
       implementation = "CatBoost native R; factor label hashing", model_files = model_files)
}

if (sys.nframe() == 0L) {
  source(file.path(.ice_dir, "compare_models.R"), local = TRUE)
  model_cli(NAME, GRID, DEFAULT_CONFIG, fit_predict)
}

