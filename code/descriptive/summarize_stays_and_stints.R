# Run from the project root. Only aggregate results leave this script.
source("code/full/initialize_analysis.R")
out <- "data/full/descriptives"
save_table <- function(data, name) {
  write_csv(data, file.path(out, paste0(name, ".csv")))
}
# Use stay admission for both tables so that stints belong to the same cohort.
admission_month <- function(data) {
  as.Date(format(data$stay_book_in_date_time, "%Y-%m-01", tz = "UTC"))
}
profile_fields <- function(data, unit) {
  month <- factor(admission_month(data))
  totals <- tabulate(month)
  stopifnot(sum(totals) == nrow(data))
  # Count blank strings separately. Keep substantive codes such as Unknown intact.
  map_dfr(names(data), function(field) {
    x <- data[[field]]
    absent <- tabulate(month[is.na(x)], length(totals))
    blank <- if (is.character(x) || is.factor(x)) {
      tabulate(month[as.character(x) %in% ""], length(totals))
    } else 0L
    tibble(unit, field, month = as.Date(levels(month)), rows = totals,
           na_count = absent, empty_count = blank, missing = absent + blank,
           share = missing / rows)
  })
}
stays <- read_rds("data/full/stays_clean.rds")
stopifnot(!anyDuplicated(stays$stay_ID), !anyNA(stays$stay_ID))
stay_profile <- profile_fields(stays, "Stay")
stints <- read_rds("data/full/stints_clean.rds")
print(names(stints))
link <- match(stints$stay_ID, stays$stay_ID)
stopifnot(!anyNA(link), all(stints$stay_book_in_date_time == stays$stay_book_in_date_time[link]))
# Recount after deduplication. The supplied n_stints can include removed records.
stays$clean_stints <- tabulate(link, nrow(stays))
print(table(stays$clean_stints))
print(summary(stays$age_at_stay_book_in_approximate))
fields <- bind_rows(stay_profile, profile_fields(stints, "Stint"))
save_table(fields, "monthly_missingness")
fields |> group_by(unit, field) |>
  summarise(across(c(rows, na_count, empty_count, missing), sum), share = missing / rows,
            .groups = "drop") |> arrange(unit, desc(share)) |> save_table("field_missingness")
rm(stints, fields, link)
invisible(gc())
stays <- stays |> mutate(month = admission_month(stays))
stays |> group_by(month) |>
  summarise(first_day = min(as.Date(stay_book_in_date_time, tz = "UTC")),
            last_day = max(as.Date(stay_book_in_date_time, tz = "UTC")),
            admissions = n(), stints = sum(clean_stints), no_exit = sum(is.na(stay_book_out_date_time)),
            durations = sum(!is.na(stay_length_days)),
            p25_days = quantile(stay_length_days, .25, na.rm = TRUE),
            median_days = median(stay_length_days, na.rm = TRUE),
            p75_days = quantile(stay_length_days, .75, na.rm = TRUE),
            p90_days = quantile(stay_length_days, .90, na.rm = TRUE)) |>
  save_table("monthly_cohorts")
# Left-closed bins retain fractional days. Missing lengths remain a separate category.
distribution <- function(values, breaks, labels, measure) {
  group <- cut(values, breaks, labels, right = FALSE)
  stopifnot(all(is.na(group) == is.na(values)))
  tibble(month = stays$month, category = factor(coalesce(as.character(group), "Missing"),
                                               levels = c(labels, "Missing"))) |>
    count(month, category, .drop = FALSE, name = "stays") |>
    group_by(month) |> mutate(share = stays / sum(stays), measure = measure) |> ungroup()
}
bind_rows(
  distribution(stays$stay_length_days, c(0, 7, 30, 90, 180, Inf),
               c("Under 7", "7 to <30", "30 to <90", "90 to <180", "180+"), "Days"),
  distribution(stays$clean_stints, c(0, 1:6, Inf), c(as.character(0:5), "6+"), "Stints"),
  distribution(stays$age_at_stay_book_in_approximate, c(-Inf, 18, 25, 35, 45, 55, 65, Inf),
               c("Under 18", "18-24", "25-34", "35-44", "45-54", "55-64", "65+"), "Age"),
  stays |> count(month, category = stay_release_reason_simple, name = "stays") |>
    group_by(month) |> mutate(share = stays / sum(stays), measure = "Release") |> ungroup()
) |> save_table("monthly_distributions")
