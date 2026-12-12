# Native R equal-weight blend of the three saved historical comparator families.
# Run after its three constituent model scripts on the same features and stage:
#   Rscript equal_weight_blend.R --folder features --output-dir results --stage final
# Members and weights are fixed; this script never selects them using holdout labels.
# These forecasts combine new R refits. They do not inherit the original fitted
# Python estimators' validation. The original frozen elastic net is unchanged.

NAME <- "top_three_blend"
MEMBERS <- c("lightgbm_no_calendar", "lightgbm", "elastic_net")

combine_forecasts <- function(forecasts, members = MEMBERS) {
  # forecasts: named list of aligned numeric probability vectors, one per model.
  # Caller checks arrival keys before combining. Return: one numeric vector.
  if (!length(members) || anyDuplicated(members)) {
    stop("Blend members must be nonempty and unique.", call. = FALSE)
  }
  missing <- setdiff(members, names(forecasts))
  if (length(missing)) {
    stop("Missing blend members: ", paste(missing, collapse = ", "), call. = FALSE)
  }
  vectors <- lapply(members, function(name) as.numeric(forecasts[[name]]))
  if (length(unique(lengths(vectors))) != 1L || any(vapply(
    vectors, function(p) anyNA(p) || any(!is.finite(p)) || any(p < 0 | p > 1), logical(1)
  ))) {
    stop("Blend constituents must be equally sized, aligned probabilities in [0, 1].", call. = FALSE)
  }
  Reduce(`+`, vectors) / length(vectors)
}

if (sys.nframe() == 0L) {
  script_arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  script_dir <- if (length(script_arg)) {
    dirname(normalizePath(sub("^--file=", "", script_arg[[1L]]), mustWork = TRUE))
  } else getwd()
  source(file.path(script_dir, "compare_models.R"), local = TRUE)
  tryCatch(blend_cli(), error = function(error) {
    message("ERROR: ", conditionMessage(error))
    quit(status = 1L)
  })
}
