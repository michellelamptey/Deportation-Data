fit_timing <- function(rows, x, horizons) {
  # Aalen-Johansen curves combine the observed return and exit processes.
  curve <- function(data) {
    data$event <- factor(data$state, levels = c("censored","return","exit"))
    fit <- survival::survfit(survival::Surv(day, event) ~ 1, data = data, se.fit = FALSE)
    c(0, fit$pstate[, "return"])[1L + findInterval(horizons, fit$time)]
  }
  fit_cause <- function(cause) {
    train <- mutate(x, time = pmin(rows$day, max(horizons)),
      event = rows$state == cause & rows$day <= max(horizons))
    log_step("Estimating ",cause," hazards on ",nrow(train)," stays")
    cox <- survival::coxph(survival::Surv(time, event) ~ ., data = train, ties = "breslow")
    stopifnot(!anyNA(coef(cox)))
    hazard <- survival::basehaz(cox, centered = TRUE)
    baseline <- c(0, hazard$hazard)[1L + findInterval(seq_len(max(horizons)), hazard$time)]
    forest <- ranger::ranger(survival::Surv(time, event) ~ ., data = train,
      min.node.size = 100L, num.trees = 48L, num.threads = 5L, max.depth = 7L,
      splitrule = "extratrees", num.random.splits = 3L,
      time.interest = seq_len(max(horizons)), seed = 812L, oob.error = FALSE)
    list(coefficients = coef(cox), center = cox$means, baseline = baseline, forest = forest)
  }
  list(horizons = horizons, overall = curve(rows),
    strata = map(split(rows, rows$hold), curve), back = fit_cause("return"),
    exit = fit_cause("exit"), predictors = names(x))
}

predict_timing <- function(fit, x) {
  stopifnot(requireNamespace("ranger", quietly = TRUE))
  # Integrate the daily increments of the two cause-specific cumulative hazards.
  # Remove both types of events from future risk and credit only returns.
  days <- seq_len(max(fit$horizons))
  increments <- function(component, engine) {
    if (engine == "cox") {
      centered <- sweep(as.matrix(x), 2L, component$center, "-")
      relative <- exp(as.numeric(centered %*% component$coefficients))
      cumulative <- outer(relative, component$baseline)
    } else {
      forecast <- predict(component$forest, data = x, num.threads = 4L)
      cumulative <- cbind(0, forecast$chf)[, 1L + findInterval(days, forecast$unique.death.times), drop = FALSE]
    }
    change <- cumulative - cbind(0, cumulative[, -length(days), drop = FALSE])
    stopifnot(min(change) >= -1e-8)
    pmax(change, 0)
  }
  combine <- function(engine) {
    back <- increments(fit$back, engine)
    exit <- increments(fit$exit, engine)
    total <- back + exit
    still_in_custody <- rep(1, nrow(x))
    cumulative <- rep(0, nrow(x))
    estimates <- matrix(0, nrow = nrow(x), ncol = length(days))
    for (day in days) {
      increment <- total[, day]
      return_share <- back[, day] / pmax(increment, 1e-14)
      cumulative <- cumulative + still_in_custody * (-expm1(-increment)) * return_share
      still_in_custody <- still_in_custody * exp(-increment)
      estimates[, day] <- cumulative
    }
    estimates[, fit$horizons, drop = FALSE]
  }
  overall <- matrix(rep(fit$overall, each = nrow(x)), nrow = nrow(x))
  stratified <- do.call(rbind, fit$strata)[as.character(x$origin_hold), , drop = FALSE]
  probabilities <- list(overall_aj = overall, hold_aj = stratified,
                        cox_pair = combine("cox"), survival_forest = combine("forest"))
  walk(probabilities, function(scores) {
    stopifnot(all(is.finite(scores)), all(scores >= 0 & scores <= 1),
              all(scores[, 2:3] >= scores[, 1:2] - 1e-12))
  })
  probabilities
}
