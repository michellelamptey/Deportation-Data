score_candidates <- function(fold, specs, save_fits = FALSE) {
  fits <- vector("list", nrow(specs))
  forecasts <- vector("list", nrow(specs))
  for (index in seq_len(nrow(specs))) {
    spec <- specs[index, ]
    log_step(fold$info$target," ",fold$info$phase," ",fold$info$fold," ",spec$model," ",spec$size)
    fit <- fit_one(spec, fold$x, fold$y)
    probability <- predict_one(spec, fit, fold$new, fold$holdout$pooled)
    forecasts[[index]] <- fold$holdout |>
      mutate(fold = fold$info$fold, candidate = spec$candidate, model = spec$model, score = probability)
    if (save_fits) fits[index] <- list(fit)
  }
  list(scores = list_rbind(forecasts), engines = set_names(fits, specs$model))
}
