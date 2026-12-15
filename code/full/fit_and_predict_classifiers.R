fit_one <- function(spec, x, y) {
  method <- spec$model
  set.seed(812)
  if (method == "overall") return(mean(y))
  if (method == "pooled") return(NULL)
  if (method %in% c("ridge", "elastic_net", "curved_net")) {
    # glmnet standardizes within training and leaves the intercept unpenalized.
    fit <- glmnet::glmnet(logistic_inputs(x, method == "curved_net"), as.integer(y),
      family = "binomial", alpha = if (method == "ridge") 0 else 0.5,
      lambda = c(0.1, 0.03, 0.01, 0.002), standardize = TRUE)
    stopifnot(fit$jerr == 0)
    return(fit)
  }
  if (method %in% c("random_forest","extra_trees")) {
    extra <- method == "extra_trees"
    return(ranger::ranger(x = x, y = factor(y, levels = c(FALSE, TRUE)),
      probability = TRUE, splitrule = if (extra) "extratrees" else "gini",
      replace = !extra, sample.fraction = 1, num.trees = 64L, max.depth = 10L,
      min.node.size = as.integer(spec$size), num.threads = 6L,
      oob.error = FALSE, seed = 812L))
  }
  stopifnot(method == "xgboost")
  training <- xgboost::xgb.DMatrix(as.matrix(x), label = as.integer(y), nthread = 5L)
  fit <- xgboost::xgb.train(
    params = list(objective = "binary:logistic", tree_method = "hist",
      max_depth = as.integer(spec$size), eta = 0.04, min_child_weight = 8,
      subsample = 0.85, colsample_bytree = 0.85, nthread = 5L, seed = 812L),
    data = training, nrounds = 100L, verbose = 0)
  xgboost::xgb.save.raw(fit, raw_format = "ubj")
}

predict_one <- function(spec, engine, x, pooled) {
  method <- spec$model
  if (method == "overall") return(rep(engine, nrow(x)))
  if (method == "pooled") return(pooled)
  if (method %in% c("ridge","elastic_net","curved_net")) {
    stopifnot(requireNamespace("glmnet", quietly = TRUE))
    return(as.numeric(predict(engine, newx = logistic_inputs(x, method == "curved_net"),
                              s = spec$size, type = "response")))
  }
  if (method %in% c("random_forest","extra_trees")) {
    stopifnot(requireNamespace("ranger", quietly = TRUE))
    return(predict(engine, data = x, num.threads = 6L)$predictions[, "TRUE"])
  }
  booster <- xgboost::xgb.load.raw(engine)
  as.numeric(predict(booster, xgboost::xgb.DMatrix(as.matrix(x), nthread = 5L)))
}
