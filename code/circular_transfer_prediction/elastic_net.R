# Native R elastic-net logistic regression: glmnet.
# Rscript elastic_net.R --folder features --output-dir results
# Preserves the feature definitions, alpha=0.2, C=0.025 and 300,000-row fit cap.
# lambda=1/(n_fit*C) matches the unweighted average-loss penalty scaling.
# Uses population SD, training-only rare-level pooling, and zero vectors for
# wholly unseen categories. R sampling/solver differ from the original SAGA fit.
# This is a new R fit, not the previously frozen estimator or its validation.
# Sources: https://glmnet.stanford.edu/articles/glmnet.html
# https://scikit-learn.org/1.7/modules/linear_model.html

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


NAME <- "elastic_net"
GRID <- list(list(C = 0.025))
DEFAULT_CONFIG <- list(C = 0.025)

log_inputs <- function(frame) {
  rates <- as.matrix(frame[RATE_COLS])
  rates <- qlogis(pmin(pmax(rates, 0.0001), 0.9999))
  counts <- as.matrix(frame[COUNT_COLS])
  missing <- 1 * is.na(counts)
  counts[is.na(counts)] <- 0
  counts <- log1p(pmax(counts, 0))
  hour <- frame$arrival_hour * (2 * pi / 24)
  weekday <- frame$arrival_weekday * (2 * pi / 7)
  month <- frame$arrival_month * (2 * pi / 12)
  values <- cbind(rates, counts, missing, sin(hour), cos(hour),
                  sin(weekday), cos(weekday), sin(month), cos(month), frame$calendar_day)
  colnames(values) <- c(paste0("logit_", RATE_COLS), paste0("log_", COUNT_COLS),
                       paste0("missing_", COUNT_COLS),
                       "sin_hour", "cos_hour", "sin_weekday", "cos_weekday",
                       "sin_month", "cos_month", "calendar_day")
  storage.mode(values) <- "double"
  values
}

category_encoder <- function(train) {
  lapply(setNames(CODES, CODES), function(column) {
    counts <- table(as.character(train[[column]]))
    list(frequent = sort(names(counts[counts >= 8L]), method = "radix"),
         rare = sort(names(counts[counts < 8L]), method = "radix"))
  })
}

encode_categories <- function(frame, encoder) {
  matrices <- lapply(names(encoder), function(column) {
    mapping <- encoder[[column]]
    n_frequent <- length(mapping$frequent)
    n_columns <- n_frequent + as.integer(length(mapping$rare) > 0L)
    values <- as.character(frame[[column]])
    indices <- match(values, mapping$frequent)
    if (length(mapping$rare)) indices[values %in% mapping$rare] <- n_frequent + 1L
    known <- !is.na(indices) # Unseen categories stay all-zero, never an NA row.
    out <- Matrix::sparseMatrix(i = which(known), j = indices[known], x = 1,
                               dims = c(nrow(frame), n_columns))
    colnames(out) <- paste0(column, "_level_", seq_len(n_columns))
    out
  })
  do.call(cbind, matrices)
}

fit_predict <- function(train, test, config = DEFAULT_CONFIG, save_target = NULL,
                        threads = THREADS, seed = SEED) {
  require_packages(c("glmnet", "Matrix"))
  if (!is.finite(config$C) || config$C <= 0) stop("C must be positive.")
  set.seed(seed)
  sampled <- if (nrow(train) > 300000L) sort(sample.int(nrow(train), 300000L)) else seq_len(nrow(train))
  fit_data <- train[sampled, , drop = FALSE]
  continuous <- log_inputs(fit_data)
  center <- colMeans(continuous)
  centered <- sweep(continuous, 2L, center, "-")
  scale <- sqrt(colMeans(centered^2)) # StandardScaler uses denominator n.
  scale[!is.finite(scale) | scale == 0] <- 1
  transform_numeric <- function(x) pmin(pmax(sweep(sweep(x, 2L, center, "-"), 2L, scale, "/"), -7.5), 7.5)
  encoder <- category_encoder(fit_data)
  a <- cbind(Matrix::Matrix(transform_numeric(continuous), sparse = TRUE),
             encode_categories(fit_data, encoder))
  b <- cbind(Matrix::Matrix(transform_numeric(log_inputs(test)), sparse = TRUE),
             encode_categories(test, encoder))
  lambda <- 1 / (nrow(fit_data) * config$C)
  started <- proc.time()[["elapsed"]]
  model <- glmnet::glmnet(x = a, y = as.integer(fit_data$direct_return),
                         family = "binomial", alpha = 0.2, lambda = lambda,
                         standardize = FALSE, intercept = TRUE,
                         thresh = 1e-7, maxit = 100000L)
  probability <- clip_prob(as.numeric(predict(model, newx = b, s = lambda, type = "response")))
  elapsed <- proc.time()[["elapsed"]] - started
  model_files <- character()
  if (!is.null(save_target)) {
    dir.create(dirname(save_target), recursive = TRUE, showWarnings = FALSE)
    model_files <- paste0(save_target, ".rds")
    saveRDS(list(family = NAME, model = model, lambda = lambda, config = config,
                 preprocessing = list(center = center, scale = scale, encoder = encoder),
                 features = FEATURES, categorical = CODES, sampled_rows = sampled,
                 implementation = "glmnet native R refit; not frozen Python weights"),
            model_files, version = 3)
  }
  list(predictions = probability, fit_seconds = elapsed, fitted_rows = length(sampled),
       implementation = "glmnet binomial elastic net, alpha=0.2; R refit",
       model_files = model_files)
}

if (sys.nframe() == 0L) {
  source(file.path(.ice_dir, "compare_models.R"), local = TRUE)
  model_cli(NAME, GRID, DEFAULT_CONFIG, fit_predict)
}

