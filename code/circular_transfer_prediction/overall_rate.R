# Overall-rate benchmark; resolved eligible training prevalence only.
# Rscript overall_rate.R --folder features --output-dir results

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


NAME <- "overall_rate"
GRID <- list(list())
DEFAULT_CONFIG <- list()

fit_predict <- function(train, test, config = DEFAULT_CONFIG, save_target = NULL,
                        threads = THREADS, seed = SEED) {
  if (length(config)) stop("This benchmark has no adjustable parameters.")
  if (!nrow(train) || anyNA(train$direct_return)) stop("Resolved training labels are required.")
  started <- proc.time()[["elapsed"]]
  probability <- rep(mean(as.numeric(train$direct_return)), nrow(test))
  list(predictions = probability, fit_seconds = proc.time()[["elapsed"]] - started,
       implementation = "Training prevalence benchmark", model_files = character())
}

if (sys.nframe() == 0L) {
  source(file.path(.ice_dir, "compare_models.R"), local = TRUE)
  model_cli(NAME, GRID, DEFAULT_CONFIG, fit_predict)
}

