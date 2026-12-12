# Native R fitting and comparison of the ICE direct-return model families.
#
# Full workflow, from the directory containing these scripts:
#   Rscript load_data.R --data-dir /path/to/data/processed --output-dir features
#   Rscript compare_models.R --folder features --output-dir results --run
#
# Individual models, then compare existing predictions:
#   Rscript elastic_net.R --folder features --output-dir results
#   Rscript pooled_route.R --folder features --output-dir results
#   Rscript compare_models.R --folder features --output-dir results --models elastic_net pooled_route
#
# Add --overwrite to replace this stage's runtime outputs. Dependency setup is
# documented in load_data.R and each model script. Missing algorithms fail with
# an installation message; they are never silently excluded from a comparison.
#
# This is an R implementation, with native R estimators. Elastic net, Extra Trees,
# and the histogram-boosting proxy differ from the original scikit-learn fits.
# Every output manifest records the actual implementation. New R fits require
# their own assessment and do not inherit earlier Python performance claims.
# The original frozen elastic-net artifact is never loaded or modified here.
# Independent evaluation after June 2026 remains outside this historical script.
#
# Fixed temporal partitions, coverage groups, metric definitions, calibration
# bins and person-clustered paired Brier intervals follow the recovered protocol.
# --stage tune/select evaluates the saved parameter intent retrospectively; it
# does not reproduce a grid search or create an untouched validation set. Rankings
# are descriptive. No comparison result selects, recalibrates, or overwrites the
# original frozen model. Only prior outcome histories are present in predictors.
#
# Unknown outcomes retain forecasts and coverage counts but do not enter scores.
# Comparisons require the same feature-file SHA-256, arrival keys, outcomes and
# metadata. There is no silent intersection of model-specific scored cohorts.
#
# Model interface:
# fit_predict(train, test, config, save_target, threads, seed) returns a list with
# predictions (length nrow(test), numeric [0,1]), fit_seconds (numeric scalar),
# implementation (character scalar), and optional model_files (character paths).
# save_target is a filename PREFIX; models choose a native serialization suffix.
# External-pointer models must use their package's native save API, not saveRDS
# of the pointer alone. Comparison reads predictions, never fitted estimators.

ICE_COMPARE_DIR <- local({
  preferred <- getOption("ice.scripts.dir", NULL)
  candidate <- NULL
  if (!is.null(preferred)) {
    candidate <- preferred
  } else {
    for (frame in rev(sys.frames())) {
      if (!is.null(frame$ofile)) {
        candidate <- dirname(frame$ofile)
        break
      }
    }
    if (is.null(candidate)) {
      arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
      candidate <- if (length(arg)) dirname(sub("^--file=", "", arg[[1L]])) else getwd()
    }
  }
  normalizePath(candidate, winslash = "/", mustWork = TRUE)
})

if (!exists("load_stage", mode = "function", inherits = TRUE)) {
  source(file.path(ICE_COMPARE_DIR, "load_data.R"), local = TRUE)
}

ICE_MODEL_SCRIPTS <- c(
  overall_rate = "overall_rate.R",
  pooled_route = "pooled_route.R",
  elastic_net = "elastic_net.R",
  extra_trees = "extra_trees.R",
  hist_gradient_boost = "histogram_gradient_boosting.R",
  lightgbm = "lightgbm_model.R",
  lightgbm_no_calendar = "lightgbm_no_calendar.R",
  xgboost = "xgboost_model.R",
  catboost = "catboost_model.R"
)
ICE_BLEND_NAME <- "top_three_blend"
ICE_BLEND_MEMBERS <- c("lightgbm_no_calendar", "lightgbm", "elastic_net")
ICE_ENGINE_DEPENDENCIES <- list(
  overall_rate = character(), pooled_route = character(),
  elastic_net = c("glmnet", "Matrix"), extra_trees = "ranger",
  hist_gradient_boost = "lightgbm", lightgbm = "lightgbm", lightgbm_no_calendar = "lightgbm",
  xgboost = "xgboost", catboost = "catboost"
)
ICE_STAGES <- c("tune", "select", "final")
ICE_KEYS <- c("partition", "stay_id", "visit_number")
ICE_META_COLUMNS <- c(
  "partition", "person_id", "stay_id", "visit_number", "arrived_at", "resolved_at",
  "origin_code", "destination_code", "direct_return", "route_labels",
  "stay_in_training", "person_in_training", "resolved_by_period_end"
)

ice_versions <- function() {
  packages <- c("DBI", "duckdb", "digest", "Matrix", "glmnet", "ranger", "lightgbm", "xgboost", "catboost")
  versions <- lapply(packages, function(package) {
    tryCatch(as.character(utils::packageVersion(package)), error = function(error) NA_character_)
  })
  names(versions) <- packages
  c(list(R = as.character(getRversion())), versions)
}

ice_check_dependencies <- function(models) {
  required <- unique(unlist(ICE_ENGINE_DEPENDENCIES[models], use.names = FALSE))
  missing <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
  if (!length(missing)) return(invisible(TRUE))
  pieces <- paste0("Missing native R engine packages: ", paste(missing, collapse = ", "), ".")
  cran <- setdiff(missing, "catboost")
  if (length(cran)) {
    quoted <- paste(sprintf('"%s"', cran), collapse = ", ")
    pieces <- c(pieces, paste0("In R, install.packages(c(", quoted, "))."))
  }
  if ("catboost" %in% missing) {
    # Official Windows binary installation currently uses CatBoost 1.2.10.
    # Use the command on the official page matching the user's OS and R version.
    pieces <- c(pieces,
      "CatBoost requires its native R binary or source installation; it is not installed here automatically.",
      "Use https://catboost.ai/docs/en/installation/r-installation-binary-installation (Windows binary example: 1.2.10).")
  }
  stop(paste(pieces, collapse = "\n"), call. = FALSE)
}

ice_paths <- function(output_dir, stage, name) {
  if (!stage %in% ICE_STAGES || !name %in% c(names(ICE_MODEL_SCRIPTS), ICE_BLEND_NAME)) {
    stop("Unknown stage or registered model name.", call. = FALSE)
  }
  prefix <- file.path(output_dir, paste0(stage, "_", name))
  list(prefix = prefix, predictions = paste0(prefix, "_predictions.rds"),
       manifest = paste0(prefix, "_manifest.rds"))
}

ice_check_writes <- function(paths, overwrite = FALSE) {
  existing <- paths[file.exists(paths)]
  if (length(existing) && !overwrite) {
    stop("Output exists. Use --overwrite to replace: ", paste(existing, collapse = ", "), call. = FALSE)
  }
  invisible(TRUE)
}

ice_model_outputs <- function(paths) {
  files <- if (dir.exists(dirname(paths$prefix))) {
    list.files(dirname(paths$prefix), full.names = TRUE)
  } else character()
  # Dot suffixes are native models; preprocessing can survive an interrupted fit.
  c(paths$predictions, paths$manifest, paste0(paths$prefix, "_preprocessing.rds"),
    files[startsWith(basename(files), paste0(basename(paths$prefix), "."))])
}

ice_atomic_rds <- function(object, destination) {
  dir.create(dirname(destination), recursive = TRUE, showWarnings = FALSE)
  temporary <- tempfile(pattern = paste0(basename(destination), ".tmp_"), tmpdir = dirname(destination))
  on.exit(if (file.exists(temporary)) unlink(temporary), add = TRUE)
  saveRDS(object, temporary, compress = "gzip", version = 3L)
  if (file.exists(destination)) unlink(destination)
  if (!file.rename(temporary, destination)) stop("Could not commit ", destination, call. = FALSE)
  invisible(destination)
}

ice_context <- function(folder, stage) {
  source_file <- file.path(folder, paste0(stage, ".parquet"))
  if (!file.exists(source_file)) stop("Missing ", source_file, ". Run load_data.R first.", call. = FALSE)
  info_before <- file.info(source_file)[, c("size", "mtime")]
  partitions <- load_stage(folder, stage)
  train <- partitions$train
  test <- partitions$test
  if (!nrow(train) || !nrow(test)) stop("Both training and evaluation arrivals are required.", call. = FALSE)
  if (anyNA(train$direct_return)) stop("Training outcomes cannot be unknown.", call. = FALSE)
  if (length(unique(train$direct_return)) != 2L) {
    stop("Training data must contain both outcome classes for this comparison.", call. = FALSE)
  }
  checksum <- file_sha256(source_file)
  if (!identical(info_before, file.info(source_file)[, c("size", "mtime")])) {
    stop("Feature input changed during loading. Retry with a stable feature file.", call. = FALSE)
  }
  list(train = train, test = test, source = normalizePath(source_file, winslash = "/"), checksum = checksum)
}

ice_keys <- function(frame) {
  if (!all(ICE_KEYS %in% names(frame)) || anyNA(frame[ICE_KEYS])) {
    stop("Arrival keys must be present and nonmissing.", call. = FALSE)
  }
  # Length-prefixed fields avoid delimiter collisions in source identifiers.
  fields <- lapply(frame[ICE_KEYS], function(column) {
    text <- as.character(column)
    paste0(nchar(text, type = "bytes"), ":", text)
  })
  do.call(paste, c(fields, sep = "|"))
}

make_metadata <- function(train, test, stage) {
  required <- ICE_META_COLUMNS[seq_len(10L)]
  missing <- setdiff(required, names(test))
  if (length(missing)) stop("Missing evaluation metadata: ", paste(missing, collapse = ", "), call. = FALSE)
  meta <- as.data.frame(test[required], stringsAsFactors = FALSE)
  rownames(meta) <- NULL
  if (anyDuplicated(ice_keys(meta))) stop("Evaluation keys must be unique.", call. = FALSE)
  meta$stay_in_training <- meta$stay_id %in% train$stay_id
  meta$person_in_training <- meta$person_id %in% train$person_id
  meta$resolved_by_period_end <- FALSE
  cutoffs <- if (stage == "final") {
    c(jan_mar = "2026-04-01", apr_jun = "2026-07-01")
  } else c(validation = if (stage == "tune") "2025-10-01" else "2026-01-01")
  if (length(setdiff(unique(meta$partition), names(cutoffs)))) {
    stop("Unexpected evaluation partitions for ", stage, call. = FALSE)
  }
  for (partition in names(cutoffs)) {
    selected <- meta$partition == partition
    date <- as.POSIXct(cutoffs[[partition]], tz = "UTC")
    meta$resolved_by_period_end[selected] <- !is.na(meta$resolved_at[selected]) & meta$resolved_at[selected] < date
  }
  meta
}

ice_probabilities <- function(predictions, expected_n, name) {
  if (!is.numeric(predictions) || !is.null(dim(predictions)) || length(predictions) != expected_n ||
      anyNA(predictions) || any(!is.finite(predictions)) || any(predictions < 0 | predictions > 1)) {
    stop("Invalid probability vector for ", name, "; expected ", expected_n, " values in [0,1].", call. = FALSE)
  }
  as.numeric(predictions)
}

ice_write_predictions <- function(name, stage, output_dir, meta, probabilities, manifest, overwrite = FALSE) {
  paths <- ice_paths(output_dir, stage, name)
  ice_check_writes(c(paths$predictions, paths$manifest), overwrite)
  frame <- meta
  frame[[paste0("p_", name)]] <- ice_probabilities(probabilities, nrow(meta), name)
  ice_atomic_rds(frame, paths$predictions)
  manifest$schema_version <- 1L
  manifest$language <- "R"
  manifest$stage <- stage
  manifest$model <- name
  manifest$prediction_rows <- nrow(frame)
  manifest$prediction_file <- basename(paths$predictions)
  manifest$prediction_file_sha256 <- file_sha256(paths$predictions)
  # Manifest is written last. A partial run cannot certify new predictions.
  ice_atomic_rds(manifest, paths$manifest)
  invisible(manifest)
}

fit_one <- function(name, fit_predict, default_config, config, train, test, source_file,
                    source_hash, output_dir, stage, threads = THREADS, overwrite = FALSE) {
  paths <- ice_paths(output_dir, stage, name)
  ice_check_writes(ice_model_outputs(paths), overwrite)
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  if (overwrite && file.exists(paths$manifest)) unlink(paths$manifest)
  result <- fit_predict(train, test, config = config, save_target = paths$prefix, threads = threads, seed = SEED)
  if (!is.list(result) || !is.numeric(result$fit_seconds) || length(result$fit_seconds) != 1L ||
      !is.finite(result$fit_seconds) || result$fit_seconds < 0 ||
      !is.character(result$implementation) || length(result$implementation) != 1L || !nzchar(result$implementation)) {
    stop("Model must report fit_seconds and its actual R implementation: ", name, call. = FALSE)
  }
  meta <- make_metadata(train, test, stage)
  probabilities <- ice_probabilities(result$predictions, nrow(meta), name)
  model_files <- if (is.null(result$model_files)) character() else as.character(result$model_files)
  if (anyNA(model_files) || any(!file.exists(model_files))) {
    stop("A reported native model artifact was not saved by ", name, call. = FALSE)
  }
  model_hashes <- lapply(model_files, file_sha256)
  names(model_hashes) <- basename(model_files)
  manifest <- list(
    source_feature_file = source_file, source_feature_sha256 = source_hash,
    training_rows = nrow(train), training_positives = sum(train$direct_return),
    fitted_rows = if (!is.null(result$fitted_rows)) result$fitted_rows else nrow(train),
    config = config, matches_saved_parameter_intent = isTRUE(all.equal(config, default_config, check.attributes = FALSE)),
    implementation = result$implementation, seed = SEED, threads = threads,
    fit_seconds = result$fit_seconds, package_versions = ice_versions(),
    model_script_sha256 = file_sha256(file.path(ICE_COMPARE_DIR, ICE_MODEL_SCRIPTS[[name]])),
    model_files = model_files, model_file_sha256 = model_hashes,
    evaluation_role = if (stage == "final") "historical_holdout_R_refit" else "retrospective_development_R_refit",
    original_frozen_model = "elastic_net", original_frozen_artifact_modified = FALSE,
    inherits_original_validation = FALSE,
    new_untouched_period_validation = "pending; post-June validation is outside these historical scripts"
  )
  ice_write_predictions(name, stage, output_dir, meta, probabilities, manifest, overwrite)
  cat(sprintf("Saved %s: %s predictions; %.2f seconds; implementation=%s\n",
              name, format(nrow(meta), big.mark = ","), result$fit_seconds, result$implementation))
  probabilities
}

read_one <- function(name, stage, output_dir, expected_meta, source_hash) {
  paths <- ice_paths(output_dir, stage, name)
  for (key in c("predictions", "manifest")) {
    if (!file.exists(paths[[key]])) {
      stop("Missing ", name, " ", key, ": ", paths[[key]], ". Run its script or compare_models.R --run.", call. = FALSE)
    }
  }
  manifest <- readRDS(paths$manifest)
  if (!identical(manifest$model, name) || !identical(manifest$stage, stage) || !identical(manifest$language, "R")) {
    stop("Wrong model, stage, or language in manifest for ", name, call. = FALSE)
  }
  if (!identical(manifest$source_feature_sha256, source_hash)) {
    stop(name, " used a different feature file. Regenerate its predictions.", call. = FALSE)
  }
  if (!identical(manifest$prediction_file_sha256, file_sha256(paths$predictions))) {
    stop("Prediction checksum mismatch for ", name, call. = FALSE)
  }
  frame <- readRDS(paths$predictions)
  if (!is.data.frame(frame) || nrow(frame) != nrow(expected_meta) || !identical(manifest$prediction_rows, nrow(frame))) {
    stop("Prediction row count or format mismatch for ", name, call. = FALSE)
  }
  missing <- setdiff(c(ICE_META_COLUMNS, paste0("p_", name)), names(frame))
  if (length(missing)) stop("Missing prediction fields for ", name, ": ", paste(missing, collapse = ", "), call. = FALSE)
  keys <- ice_keys(frame)
  if (anyDuplicated(keys)) stop("Duplicate prediction keys for ", name, call. = FALSE)
  positions <- match(ice_keys(expected_meta), keys)
  if (anyNA(positions)) stop("Arrival keys differ for ", name, "; cohort intersections are prohibited.", call. = FALSE)
  frame <- frame[positions, , drop = FALSE]
  rownames(frame) <- NULL
  for (column in ICE_META_COLUMNS) {
    if (!isTRUE(all.equal(frame[[column]], expected_meta[[column]], check.attributes = FALSE, tolerance = 0))) {
      stop("Outcome or cohort metadata mismatch for ", name, " in ", column, call. = FALSE)
    }
  }
  list(predictions = ice_probabilities(frame[[paste0("p_", name)]], nrow(expected_meta), name), manifest = manifest)
}

build_blend <- function(stage, output_dir, meta, source_file, source_hash, overwrite = FALSE) {
  environment <- new.env(parent = globalenv())
  sys.source(file.path(ICE_COMPARE_DIR, "equal_weight_blend.R"), envir = environment)
  members <- environment$MEMBERS
  saved <- lapply(members, function(name) read_one(name, stage, output_dir, meta, source_hash))
  names(saved) <- members
  forecasts <- lapply(saved, `[[`, "predictions")
  probabilities <- environment$combine_forecasts(forecasts, members)
  hashes <- lapply(saved, function(item) item$manifest$prediction_file_sha256)
  manifest <- list(
    source_feature_file = source_file, source_feature_sha256 = source_hash,
    members = members, weights = rep(1 / length(members), length(members)),
    constituent_prediction_sha256 = hashes,
    training_rows = saved[[1L]]$manifest$training_rows,
    training_positives = saved[[1L]]$manifest$training_positives,
    config = list(members = members, weights = "equal"), implementation = "Native R arithmetic mean of aligned constituent forecasts",
    constituent_implementations = lapply(saved, function(item) item$manifest$implementation),
    matches_saved_parameter_intent = all(vapply(saved, function(item) isTRUE(item$manifest$matches_saved_parameter_intent), logical(1))),
    seed = SEED, fit_seconds = 0, package_versions = ice_versions(),
    model_script_sha256 = file_sha256(file.path(ICE_COMPARE_DIR, "equal_weight_blend.R")),
    evaluation_role = if (stage == "final") "historical_holdout_R_refit" else "retrospective_development_R_refit",
    original_frozen_model = "elastic_net", original_frozen_artifact_modified = FALSE,
    inherits_original_validation = FALSE,
    new_untouched_period_validation = "pending; post-June validation is outside these historical scripts"
  )
  ice_write_predictions(ICE_BLEND_NAME, stage, output_dir, meta, probabilities, manifest, overwrite)
  probabilities
}

measures <- function(y, predictions) {
  # y: known binary outcomes; predictions: same-length numeric probabilities.
  # Average precision groups tied scores; ROC AUC gives tied pairs half credit.
  y <- as.integer(y)
  if (anyNA(y) || any(!y %in% c(0L, 1L)) || length(y) != length(predictions)) {
    stop("Metrics require aligned known binary labels.", call. = FALSE)
  }
  if (!length(y)) {
    return(list(n = 0L, positives = 0L, prevalence = NA_real_, mean_forecast = NA_real_,
                brier = NA_real_, log_loss = NA_real_, average_precision = NA_real_, roc_auc = NA_real_))
  }
  p <- clip_prob(ice_probabilities(predictions, length(y), "metric input"))
  positives <- sum(y)
  negatives <- length(y) - positives
  average_precision <- roc_auc <- NA_real_
  if (positives > 0 && negatives > 0) {
    ordered <- order(p, decreasing = TRUE)
    sorted_p <- p[ordered]
    cumulative_positive <- cumsum(y[ordered])
    endpoints <- c(which(diff(sorted_p) != 0), length(sorted_p))
    precision <- cumulative_positive[endpoints] / endpoints
    recall <- cumulative_positive[endpoints] / positives
    average_precision <- sum(diff(c(0, recall)) * precision)
    roc_auc <- (sum(rank(p, ties.method = "average")[y == 1L]) - positives * (positives + 1) / 2) / (positives * negatives)
  }
  list(n = length(y), positives = positives, prevalence = mean(y), mean_forecast = mean(p),
       brier = mean((y - p)^2), log_loss = -mean(y * log(p) + (1 - y) * log1p(-p)),
       average_precision = average_precision, roc_auc = roc_auc)
}

group_metrics <- function(meta, forecasts) {
  known <- !is.na(meta$direct_return)
  groups <- list(all_arrivals = rep(TRUE, nrow(meta)))
  for (partition in unique(meta$partition)) {
    in_period <- meta$partition == partition
    groups[[partition]] <- in_period
    subsets <- list(
      quarter_end = meta$resolved_by_period_end, new_person = !meta$person_in_training,
      new_stay = !meta$stay_in_training, unseen_route = meta$route_labels == 0,
      route_1_to_19 = meta$route_labels >= 1 & meta$route_labels <= 19, route_20_plus = meta$route_labels >= 20
    )
    for (suffix in names(subsets)) groups[[paste0(partition, "_", suffix)]] <- in_period & subsets[[suffix]]
  }
  months <- format(meta$arrived_at, "%Y-%m", tz = "UTC")
  for (month in unique(months)) groups[[month]] <- months == month
  rows <- list()
  for (cohort in names(groups)) {
    included <- groups[[cohort]]
    if (!any(included)) next
    observed <- included & known
    for (name in names(forecasts)) {
      rows[[length(rows) + 1L]] <- as.data.frame(c(
        list(cohort = cohort, model = name, scored = sum(included), unknown = sum(included & !known)),
        measures(meta$direct_return[observed], forecasts[[name]][observed])
      ), stringsAsFactors = FALSE)
    }
  }
  if (!length(rows)) return(data.frame())
  results <- do.call(rbind, rows)
  results[order(results$cohort, results$brier, results$log_loss, results$model, na.last = TRUE), , drop = FALSE]
}

calibration_diagnostics <- function(meta, forecasts) {
  boundaries <- c(0.01, 0.02, 0.05, 0.10, 0.20, 0.40, 0.70)
  rows <- list()
  for (partition in sort(unique(meta$partition))) {
    indices <- which(meta$partition == partition)
    resolved <- !is.na(meta$direct_return[indices])
    for (name in names(forecasts)) {
      p <- forecasts[[name]][indices]
      buckets <- findInterval(p, boundaries)
      for (bucket in sort(unique(buckets))) {
        selected <- buckets == bucket
        observed <- selected & resolved
        rows[[length(rows) + 1L]] <- data.frame(
          period = partition, model = name,
          lower = if (bucket == 0L) 0 else boundaries[[bucket]],
          upper = if (bucket == length(boundaries)) 1 else boundaries[[bucket + 1L]],
          scored = sum(selected), resolved = sum(observed),
          mean_forecast_resolved = if (any(observed)) mean(p[observed]) else NA_real_,
          observed_rate = if (any(observed)) mean(meta$direct_return[indices][observed]) else NA_real_,
          unknown_share = 1 - sum(observed) / sum(selected), stringsAsFactors = FALSE
        )
      }
    }
  }
  if (length(rows)) do.call(rbind, rows) else data.frame()
}

paired_brier <- function(meta, forecasts) {
  empty <- data.frame(period = character(), model = character(), people = integer(),
                      brier_difference_vs_pooled = numeric(), ci_low = numeric(), ci_high = numeric())
  if (!"pooled_route" %in% names(forecasts)) return(empty)
  rows <- list()
  for (partition in sort(unique(meta$partition))) {
    indices <- which(meta$partition == partition & !is.na(meta$direct_return))
    if (!length(indices)) next
    people <- meta$person_id[indices]
    if (anyNA(people)) stop("Person-clustered intervals require recorded person identifiers.", call. = FALSE)
    clusters <- factor(people, levels = unique(people))
    count <- as.numeric(table(clusters))
    number_people <- nlevels(clusters)
    y <- as.numeric(meta$direct_return[indices])
    reference <- (forecasts$pooled_route[indices] - y)^2
    for (name in setdiff(names(forecasts), "pooled_route")) {
      difference <- (forecasts[[name]][indices] - y)^2 - reference
      average <- mean(difference)
      standard_error <- NA_real_
      if (number_people > 1L) {
        cluster_sums <- as.numeric(rowsum(matrix(difference, ncol = 1L), clusters, reorder = FALSE))
        centered <- cluster_sums - average * count
        standard_error <- sqrt(number_people / (number_people - 1) * sum(centered^2)) / length(indices)
      }
      rows[[length(rows) + 1L]] <- data.frame(
        period = partition, model = name, people = number_people,
        brier_difference_vs_pooled = average,
        ci_low = average - 1.96 * standard_error, ci_high = average + 1.96 * standard_error,
        stringsAsFactors = FALSE
      )
    }
  }
  if (length(rows)) do.call(rbind, rows) else empty
}

ice_parse_args <- function(args = commandArgs(trailingOnly = TRUE), kind = "compare") {
  result <- list(folder = "features", output_dir = "results", stage = "final", threads = THREADS,
                 overwrite = FALSE, run = FALSE, models = c(names(ICE_MODEL_SCRIPTS), ICE_BLEND_NAME),
                 config = character(), show_grid = FALSE, help = FALSE)
  scalar <- c("--folder" = "folder", "--output-dir" = "output_dir", "--stage" = "stage", "--threads" = "threads")
  flags <- c("--overwrite" = "overwrite", "--help" = "help", "-h" = "help")
  if (kind == "compare") flags <- c(flags, "--run" = "run")
  if (kind == "model") flags <- c(flags, "--show-grid" = "show_grid")
  index <- 1L
  while (index <= length(args)) {
    arg <- args[[index]]
    if (arg %in% names(flags)) {
      result[[flags[[arg]]]] <- TRUE
      index <- index + 1L
    } else if (arg %in% names(scalar)) {
      if (index == length(args) || startsWith(args[[index + 1L]], "--")) stop("Missing value for ", arg, call. = FALSE)
      result[[scalar[[arg]]]] <- args[[index + 1L]]
      index <- index + 2L
    } else if ((arg == "--models" && kind == "compare") || (arg == "--config" && kind == "model")) {
      key <- substring(arg, 3L)
      start <- index + 1L
      index <- start
      while (index <= length(args) && !startsWith(args[[index]], "--")) index <- index + 1L
      if (index == start) stop("Missing values for ", arg, call. = FALSE)
      result[[key]] <- args[start:(index - 1L)]
    } else stop("Unknown option: ", arg, call. = FALSE)
  }
  result
}

ice_validate_args <- function(args) {
  threads <- suppressWarnings(as.numeric(args$threads))
  if (length(threads) != 1L || is.na(threads) || !is.finite(threads) || threads < 1 || threads != floor(threads)) {
    stop("--threads must be a positive integer.", call. = FALSE)
  }
  args$threads <- as.integer(threads)
  if (!args$stage %in% ICE_STAGES) stop("--stage must be tune, select, or final.", call. = FALSE)
  args$folder <- normalizePath(path.expand(args$folder), winslash = "/", mustWork = FALSE)
  args$output_dir <- normalizePath(path.expand(args$output_dir), winslash = "/", mustWork = FALSE)
  if (identical(args$folder, args$output_dir)) stop("Feature inputs and model results need separate directories.", call. = FALSE)
  if (length(setdiff(args$models, c(names(ICE_MODEL_SCRIPTS), ICE_BLEND_NAME))) || anyDuplicated(args$models)) {
    stop("--models must name unique registered models: ", paste(c(names(ICE_MODEL_SCRIPTS), ICE_BLEND_NAME), collapse = ", "), call. = FALSE)
  }
  args
}

ice_config <- function(default, text) {
  config <- default
  if (!length(text)) return(config)
  assignments <- unlist(strsplit(text, ",", fixed = TRUE), use.names = FALSE)
  used <- character()
  for (assignment in assignments) {
    pieces <- strsplit(assignment, "=", fixed = TRUE)[[1L]]
    if (length(pieces) != 2L || !nzchar(pieces[[1L]]) || !nzchar(pieces[[2L]])) {
      stop("--config uses key=value pairs separated by spaces or commas.", call. = FALSE)
    }
    name <- trimws(pieces[[1L]])
    value <- trimws(pieces[[2L]])
    if (!name %in% names(default) || name %in% used) {
      stop("Unknown or duplicated configuration key ", name, "; allowed: ", paste(names(default), collapse = ", "), call. = FALSE)
    }
    if (is.logical(default[[name]])) {
      if (!toupper(value) %in% c("TRUE", "FALSE")) stop("Expected TRUE/FALSE for ", name, call. = FALSE)
      parsed <- toupper(value) == "TRUE"
    } else if (is.numeric(default[[name]])) {
      parsed <- suppressWarnings(as.numeric(value))
      if (!is.finite(parsed)) stop("Expected a finite numeric value for ", name, call. = FALSE)
      if (is.integer(default[[name]])) {
        if (parsed != floor(parsed)) stop("Expected an integer for ", name, call. = FALSE)
        parsed <- as.integer(parsed)
      }
    } else parsed <- value
    config[[name]] <- parsed
    used <- c(used, name)
  }
  config
}

ice_help <- function(kind, name = NULL) {
  if (kind == "compare") {
    cat("Usage: Rscript compare_models.R --folder features --output-dir results [--run]\n",
        "       [--models MODEL ...] [--stage tune|select|final] [--threads 6] [--overwrite]\n",
        "Without --run, compare existing keyed .rds predictions. --run fits saved R settings first.\n",
        "Default models: ", paste(c(names(ICE_MODEL_SCRIPTS), ICE_BLEND_NAME), collapse = " "), "\n",
        "Results describe new R fits; prior Python validation does not certify them.\n", sep = "")
  } else if (kind == "model") {
    cat("Usage: Rscript ", ICE_MODEL_SCRIPTS[[name]],
        " --folder features --output-dir results [--stage final] [--threads 6]\n",
        "       [--config key=value ...] [--show-grid] [--overwrite]\n",
        "Uses saved parameter intent by default. No automatic tuning or calibration.\n", sep = "")
  } else cat("Usage: Rscript equal_weight_blend.R --folder features --output-dir results [--stage final] [--overwrite]\n")
}

model_cli <- function(name, grid, default_config, fit_predict) {
  args <- ice_parse_args(kind = "model")
  if (args$help) return(invisible(ice_help("model", name)))
  if (args$show_grid) {
    print(list(saved_parameter_intent = default_config, grid_reference = grid))
    return(invisible(NULL))
  }
  args <- ice_validate_args(args)
  config <- ice_config(default_config, args$config)
  ice_check_dependencies(name)
  context <- ice_context(args$folder, args$stage)
  fit_one(name, fit_predict, default_config, config, context$train, context$test,
          context$source, context$checksum, args$output_dir, args$stage, args$threads, args$overwrite)
  invisible(NULL)
}

blend_cli <- function() {
  args <- ice_parse_args(kind = "blend")
  if (args$help) return(invisible(ice_help("blend")))
  args <- ice_validate_args(args)
  context <- ice_context(args$folder, args$stage)
  meta <- make_metadata(context$train, context$test, args$stage)
  build_blend(args$stage, args$output_dir, meta, context$source, context$checksum, args$overwrite)
  cat("Saved ", ICE_BLEND_NAME, ": ", nrow(meta), " predictions.\n", sep = "")
  invisible(NULL)
}

comparison_main <- function() {
  args <- ice_parse_args(kind = "compare")
  if (args$help) return(invisible(ice_help("compare")))
  args <- ice_validate_args(args)
  summary_paths <- file.path(args$output_dir, paste0(args$stage, c(
    "_comparison_metrics.csv", "_calibration.csv", "_paired_brier.csv", "_comparison_manifest.rds"
  )))
  ice_check_writes(summary_paths, args$overwrite)
  needed <- setdiff(args$models, ICE_BLEND_NAME)
  if (ICE_BLEND_NAME %in% args$models) needed <- unique(c(needed, ICE_BLEND_MEMBERS))
  if (args$run) ice_check_dependencies(needed)
  context <- ice_context(args$folder, args$stage)
  meta <- make_metadata(context$train, context$test, args$stage)
  if (args$run) {
    for (name in unique(c(needed, intersect(ICE_BLEND_NAME, args$models)))) {
      ice_check_writes(ice_model_outputs(ice_paths(args$output_dir, args$stage, name)), args$overwrite)
    }
    for (name in needed) {
      model <- new.env(parent = globalenv())
      sys.source(file.path(ICE_COMPARE_DIR, ICE_MODEL_SCRIPTS[[name]]), envir = model)
      if (!identical(model$NAME, name) || !is.function(model$fit_predict)) {
        stop("Unexpected model script interface for ", name, call. = FALSE)
      }
      fit_one(name, model$fit_predict, model$DEFAULT_CONFIG, model$DEFAULT_CONFIG,
              context$train, context$test, context$source, context$checksum,
              args$output_dir, args$stage, args$threads, args$overwrite)
      rm(model)
      invisible(gc())
    }
    if (ICE_BLEND_NAME %in% args$models) {
      build_blend(args$stage, args$output_dir, meta, context$source, context$checksum, args$overwrite)
    }
  }
  saved <- lapply(args$models, function(name) read_one(name, args$stage, args$output_dir, meta, context$checksum))
  names(saved) <- args$models
  forecasts <- lapply(saved, `[[`, "predictions")
  manifests <- lapply(saved, `[[`, "manifest")
  if (ICE_BLEND_NAME %in% names(manifests)) {
    for (member in ICE_BLEND_MEMBERS) {
      component <- read_one(member, args$stage, args$output_dir, meta, context$checksum)
      expected <- manifests[[ICE_BLEND_NAME]]$constituent_prediction_sha256[[member]]
      if (!identical(expected, component$manifest$prediction_file_sha256)) {
        stop("Blend predates a constituent rerun. Rebuild equal_weight_blend.R.", call. = FALSE)
      }
    }
  }
  if (all(c("overall_rate", "pooled_route") %in% names(forecasts))) {
    unseen <- meta$route_labels == 0
    if (!identical(forecasts$overall_rate[unseen], forecasts$pooled_route[unseen])) {
      stop("Unseen-route forecasts differ from the overall baseline.", call. = FALSE)
    }
  }
  scores <- group_metrics(meta, forecasts)
  dir.create(args$output_dir, recursive = TRUE, showWarnings = FALSE)
  utils::write.csv(scores, summary_paths[[1L]], row.names = FALSE, na = "")
  utils::write.csv(calibration_diagnostics(meta, forecasts), summary_paths[[2L]], row.names = FALSE, na = "")
  utils::write.csv(paired_brier(meta, forecasts), summary_paths[[3L]], row.names = FALSE, na = "")
  summary <- list(
    language = "R", source_feature_file = context$source, source_feature_sha256 = context$checksum,
    stage = args$stage, models = args$models, training_rows = nrow(context$train), scored_rows = nrow(meta),
    resolved_rows = sum(!is.na(meta$direct_return)), unknown_rows = sum(is.na(meta$direct_return)),
    implementations = lapply(manifests, `[[`, "implementation"),
    original_frozen_model = "elastic_net", original_frozen_artifact_modified = FALSE,
    inherits_original_validation = FALSE,
    ranking_role = "descriptive R refit comparison; no selection or modification of the original frozen artifact",
    new_untouched_period_validation = "pending; no post-June validation is performed",
    paired_intervals = "Approximate 95% intervals clustered by recorded person for fixed forecasts; exclude selection, time drift and unknown-outcome uncertainty",
    paired_reference_present = "pooled_route" %in% names(forecasts),
    model_manifests = lapply(args$models, function(name) basename(ice_paths(args$output_dir, args$stage, name)$manifest)),
    package_versions = ice_versions()
  )
  names(summary$model_manifests) <- args$models
  ice_atomic_rds(summary, summary_paths[[4L]])
  print(scores[scores$cohort %in% c("all_arrivals", unique(meta$partition)), , drop = FALSE], row.names = FALSE)
  cat("\nR comparison complete. Results describe new R fits; the original frozen elastic net remains unchanged.\n")
  invisible(summary)
}

if (sys.nframe() == 0L) {
  tryCatch(comparison_main(), error = function(error) {
    message("ERROR: ", conditionMessage(error))
    quit(status = 1L)
  })
}
