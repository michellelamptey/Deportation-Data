timing_fold <- function(cohorts, freeze, end, stop_at, phase, output_dir, winner = NULL) {
  horizons <- c(30L, 90L, 151L)
  training <- timing_rows(cohorts$paths, freeze)
  test <- timing_rows(cohorts$paths, stop_at) |>
    filter(begin >= .env$freeze, begin < .env$end)
  stopifnot(all(test$begin >= freeze & test$begin < end),
            nrow(test) == sum(cohorts$paths$exact & cohorts$paths$begin >= freeze &
                                cohorts$paths$begin < end))
  rows <- cohorts$rows$start
  x <- timing_design(rows, freeze)
  train_x <- x[match(training$stay, rows$stay), ]
  test_x <- x[match(test$stay, rows$stay), ]
  stopifnot(all(training$duration >= 0), all(test$duration >= 0), nrow(training) == nrow(train_x))
  fit <- fit_timing(training, train_x, horizons)
  log_step("Scoring ",nrow(test_x)," ",phase," stays")
  blocks <- split(seq_len(nrow(test_x)),ceiling(seq_len(nrow(test_x))/5000))
  forecasts <- map(blocks, ~predict_timing(fit,test_x[.x,]))
  predicted <- map(set_names(names(forecasts[[1]])),function(key) do.call(rbind,unname(map(forecasts,key))))
  if (phase == "test") {
    fit$selected <- winner
    fit$freeze <- freeze
    fit$input_hashes <- input_hashes
    path <- file.path(output_dir, "starting_timing_models.rds")
    write_rds(fit, path, compress = "gz")
    stopifnot(isTRUE(all.equal(forecasts[[1]],predict_timing(read_rds(path),test_x[blocks[[1]],]),tolerance=1e-10)))
  }
  map(seq_along(horizons), function(column) {
    horizon <- horizons[column]
    mature <- test$begin + days(horizon) < stop_at
    known <- mature & (test$duration >= horizon | test$state != "censored")
    if (!any(known)) return(NULL)
    imap(predicted, function(probabilities, model) {
      tibble(phase, freeze, horizon, model,
        period = if (phase == "validation") "earlier" else
          if_else(test$begin[known] < cohorts$entry_end, "shared test dates", "later admissions"),
        outcome = test$state[known] == "return" & test$duration[known] <= horizon,
        score = probabilities[known, column])
    }) |> list_rbind()
  }) |> list_rbind() |>
    list(scores = _, coverage = crossing(horizon = horizons,
      period = if (phase == "test") c("shared test dates", "later admissions") else "earlier") |>
        rowwise() |> mutate(phase = phase, freeze = freeze, train_count = nrow(training),
          candidates = sum(if (period == "earlier") rep(TRUE, nrow(test)) else
            (test$begin < cohorts$entry_end) == (period == "shared test dates")),
          mature = sum((test$begin + days(horizon) < stop_at) &
            (period == "earlier" | ((test$begin < cohorts$entry_end) == (period == "shared test dates"))))) |>
        ungroup())
}
