source("code/full/initialize_analysis.R")
source("code/full/build_time_ordered_predictors.R")
source("code/full/define_prediction_cohorts.R")
source("code/full/load_prediction_methods.R")
input_hashes <- read_csv("outputs/full/inputs.csv",show_col_types=FALSE)
save_table <- function(x,name) write_csv(x,paste0("outputs/full/",name,".csv"))
# Fixed-horizon check for the first return to the starting code. A verified
# release or deportation ends the chance of returning within this stay.
# Missing follow-up censors observation. Treating an observed exit as ordinary
# censoring would instead allow that stay to remain at risk of a return.
timing_rows <- function(paths, stop_at) {
  paths |>
    filter(exact, begin < stop_at) |>
    mutate(
      exit_at = if_else(verified_exit, end, as_datetime(NA)),
      observed_to = pmin(stop_at, last_reliable, exit_at, back_at, na.rm = TRUE),
      state = case_when(observed_to >= stop_at ~ "censored",
        observed_to == last_reliable ~ "censored", observed_to == back_at ~ "return",
        observed_to == exit_at ~ "exit", TRUE ~ "censored"),
      duration = as.numeric(difftime(observed_to, begin, units = "days")),
      # Group occurrences by completed day of follow-up. Events between
      # admission and the first 24 hours count on day one.
      day = pmax(1L, ceiling(duration)),
      hold = as.integer(str_ends(origin, "HOLD"))
    )
}

timing_design <- function(rows, freeze) {
  predictors(rows, freeze)$inputs |>
    select(origin_rate, origin_history, origin_activity, origin_hold,
           weekend, month_sin, month_cos)
}
