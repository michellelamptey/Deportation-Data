# A day contributes to an outcome rate only after the event or verified exit.
# Hold rates fixed through assessment. Traffic counts need no future outcomes.
prior_totals <- function(rows, key, event_date, value, before) {
  totals <- tibble(group = key, day = event_date, value = value) |>
    filter(!is.na(day), !is.na(value)) |>
    summarise(count = n(), positive = sum(value), .by = c(group, day)) |>
    arrange(group, day) |>
    mutate(count = cumsum(count), positive = cumsum(positive), .by = group)
  joined <- tibble(group = key, before = before) |>
    left_join(totals, by = join_by(group, closest(before > day)), relationship = "many-to-one")
  stopifnot(nrow(joined) == nrow(rows), all(is.na(joined$day) | joined$day < before))
  joined |> transmute(count = coalesce(count, 0L), positive = coalesce(positive, 0),
                      latest = day)
}

predictors <- function(rows, freeze) {
  day <- as.Date(rows$when, tz = "UTC")
  before <- pmin(day, as.Date(freeze, tz = "UTC"))
  history <- function(keys) {
    prior_totals(rows, keys, as.Date(rows$known, tz = "UTC"), rows$outcome, before)
  }
  traffic <- function(keys) {
    ones <- rep(1L, nrow(rows))
    current <- prior_totals(rows, keys, day, ones, day)
    earlier <- prior_totals(rows, keys, day, ones, day - 30L)
    log1p(current$count - earlier$count)
  }
  global <- history(rep("all", nrow(rows)))
  # One neutral pseudo-observation keeps the earliest estimates finite.
  base_rate <- (global$positive + 0.5) / (global$count + 1)
  smooth <- function(past, weight) {
    (past$positive + weight * base_rate) / (past$count + weight)
  }
  origin <- history(rows$origin)
  hour_angle <- 2 * pi * hour(rows$when) / 24
  month_angle <- 2 * pi * (month(rows$when) - 1) / 12
  inputs <- tibble(
    origin_rate = smooth(origin, 20), origin_history = log1p(origin$count),
    origin_activity = traffic(rows$origin), origin_hold = as.integer(str_ends(rows$origin, "HOLD")),
    weekend = as.integer(wday(rows$when) %in% c(1, 7)),
    hour_sin = sin(hour_angle), hour_cos = cos(hour_angle),
    month_sin = sin(month_angle), month_cos = cos(month_angle)
  )
  latest <- pmax(origin$latest, global$latest, na.rm = TRUE)
  pooled <- inputs$origin_rate
  support <- origin$count
  if ("route" %in% names(rows)) {
    pair <- history(rows$route)
    destination <- history(rows$destination)
    latest <- pmax(latest, pair$latest, destination$latest, na.rm = TRUE)
    support <- pair$count
    pooled <- smooth(pair, 5)
    inputs <- inputs |>
      mutate(
        route_rate = pooled, route_history = log1p(pair$count),
        destination_rate = smooth(destination, 20), destination_history = log1p(destination$count),
        destination_hold = as.integer(str_ends(rows$destination, "HOLD")),
        destination_activity = traffic(rows$destination), route_activity = traffic(rows$route),
        custody_days = log1p(as.numeric(difftime(rows$when, rows$begin, units = "days"))),
        transfer_hours = log1p(as.numeric(difftime(rows$when, rows$from_time, units = "hours"))),
        prior_moves = log1p(rows$prior_moves), prior_destination = log1p(rows$prior_destination),
        prior_route = log1p(rows$prior_route), since_arrival = coalesce(log1p(rows$elapsed_move), -1)
      )
  }
  stopifnot(all(is.finite(as.matrix(inputs))), all(is.na(latest) | latest < before))
  list(inputs = inputs, pooled = pooled, latest = latest, support = support)
}

# For the supplied partition, use the original training rows exactly once.
# The replay is retrospective. Every other analysis enforces outcome availability.
make_fold <- function(rows, target, start, end, label_cut, phase, fold) {
  replay <- target %in% c("supplied", "supplied_features")
  if (replay) {
    training <- rows$partition == "train"
    assessment <- rows$partition == if (phase == "test") "test" else "valid"
    freeze <- min(rows$when[rows$partition == "valid"])
  } else {
    training <- rows$when < start & !is.na(rows$known) & rows$known < start
    assessment <- rows$when >= start & rows$when < end
    freeze <- start
  }
  known <- if (replay) !is.na(rows$outcome) else !is.na(rows$known) & rows$known < label_cut
  use <- assessment & known
  design <- predictors(rows, freeze)
  if (target == "supplied_features") {
    design$inputs <- rows |> select(asof_rate, origin_rate, destination_rate,
      book_in_hour, book_in_weekday, calendar_day, origin_labels, destination_labels,
      destination_arrivals_30d)
    stopifnot(!anyNA(design$inputs))
  }
  latest <- design$latest[use]
  stopifnot(!any(use & training), any(training), any(use), !anyNA(rows$outcome[training | use]),
    all(rows$when[training] < min(rows$when[assessment])),
    all(is.na(latest) | latest < as.Date(freeze)))
  info <- tibble(target, phase, fold, freeze, train = sum(training),
    train_returns = sum(rows$outcome[training]), candidates = sum(assessment),
    resolved = sum(use), unknown = sum(assessment & !known),
    positives = sum(rows$outcome[use]), latest_history = max(latest, na.rm = TRUE),
    missing_or_late_training_labels = sum(training & (is.na(rows$known) | rows$known >= freeze)),
    people_in_both = length(intersect(rows$person[training], rows$person[use])))
  if (!replay) stopifnot(info$missing_or_late_training_labels == 0L)
  holdout <- tibble(person = rows$person[use], date = as.Date(rows$when[use]),
    hold = str_ends(rows$origin[use], "HOLD"),
    seen_in_train = rows$person[use] %in% rows$person[training],
    outcome = rows$outcome[use], pooled = design$pooled[use], support = design$support[use])
  list(x = design$inputs[training, ], y = rows$outcome[training],
       new = design$inputs[use, ], holdout = holdout, info = info)
}

folds_for <- function(cohorts, target, testing = FALSE) {
  rows <- cohorts$rows[[target]]
  direct <- target == "direct"
  test_at <- if (direct) as_datetime("2026-01-01") else cohorts$test_start
  end <- if (direct) as_datetime("2026-07-01") else cohorts$entry_end
  if (testing) {
    return(list(make_fold(rows, target, test_at, end, cohorts$boundary, "test", 1L)))
  }
  if (target %in% c("supplied", "supplied_features")) {
    return(list(make_fold(rows, target, NA, NA, NA, "validation", 1L)))
  }
  # Keep the final assessment out of tuning. For admission models, leave
  # over three months after the last validation admission to observe outcomes.
  edges <- if (direct) {
    as_datetime(c("2025-04-01","2025-07-01","2025-10-01","2026-01-01"))
  } else {
    as_datetime(c("2024-09-01","2025-01-01","2025-05-01","2025-08-01"))
  }
  map(3L, function(fold) {
    make_fold(rows, target, edges[fold], edges[fold+1L], test_at, "validation", fold)
  })
}
