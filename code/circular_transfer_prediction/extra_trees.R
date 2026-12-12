# Native R Extra Trees probability forest using ranger.
# Rscript extra_trees.R --folder features --output-dir results
# Preserves 80 trees, maximum depth 20, leaf minimum 15, 75% feature sampling,
# all-row sampling within each tree and the 250,000-row overall fit cap.
# ranger and sklearn are different implementations; this is a new R fit.
# https://imbs-hl.github.io/ranger/reference/ranger.html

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


NAME <- "extra_trees"
GRID <- list(list(min_samples_leaf = 15L), list(min_samples_leaf = 40L))
DEFAULT_CONFIG <- list(min_samples_leaf = 15L)

fit_predict <- function(train, test, config = DEFAULT_CONFIG, save_target = NULL,
                        threads = THREADS, seed = SEED) {
  require_packages("ranger")
  if (!"min.bucket" %in% names(formals(ranger::ranger)))
    stop("This script needs a ranger version with min.bucket; update ranger from CRAN.")
  a <- as.data.frame(train[FEATURES])
  b <- as.data.frame(test[FEATURES])
  a[is.na(a)] <- -1
  b[is.na(b)] <- -1
  set.seed(seed)
  sampled <- if (nrow(train) > 250000L) sort(sample.int(nrow(train), 250000L)) else seq_len(nrow(train))
  started <- proc.time()[["elapsed"]]
  model <- ranger::ranger(
    x = a[sampled, , drop = FALSE],
    y = factor(as.integer(train$direct_return[sampled]), levels = c(0L, 1L)),
    probability = TRUE, splitrule = "extratrees", num.random.splits = 1L,
    num.trees = 80L, mtry = max(1L, floor(0.75 * ncol(a))),
    max.depth = 20L, min.node.size = 2L, min.bucket = as.integer(config$min_samples_leaf),
    replace = FALSE, sample.fraction = 1, num.threads = as.integer(threads),
    seed = as.integer(seed), write.forest = TRUE, oob.error = FALSE, verbose = FALSE
  )
  probability <- clip_prob(predict(model, data = b, num.threads = as.integer(threads))$predictions[, "1"])
  elapsed <- proc.time()[["elapsed"]] - started
  model_files <- character()
  if (!is.null(save_target)) {
    dir.create(dirname(save_target), recursive = TRUE, showWarnings = FALSE)
    model_files <- paste0(save_target, ".rds")
    saveRDS(list(family = NAME, model = model, config = config, features = FEATURES,
                 missing_value = -1, sampled_rows = sampled,
                 implementation = "ranger extratrees probability forest; R refit"),
            model_files, version = 3)
  }
  list(predictions = probability, fit_seconds = elapsed, fitted_rows = length(sampled),
       implementation = "ranger extratrees probability forest; R refit",
       model_files = model_files)
}

if (sys.nframe() == 0L) {
  source(file.path(.ice_dir, "compare_models.R"), local = TRUE)
  model_cli(NAME, GRID, DEFAULT_CONFIG, fit_predict)
}

