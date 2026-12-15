keep_facilities <- train |>
  count(detention_facility_first) |>
  filter(n >= lump_min) |>
  pull(detention_facility_first) |>
  as.character()
length(keep_facilities)

add_location_and_dates <- function(df) {
  df |>
    mutate(detention_facility_first = fct_other(detention_facility_first, keep = keep_facilities,
                                                other_level = "Other facility"),
           book_in_month_of_year = factor(month(stay_book_in_date_time, label = TRUE), ordered = FALSE),
           days_since_entry = as.numeric(as_date(stay_book_in_date_time) - entry_date)) |>
    select(-any_of(c("city_first", "county_first",
                     "federal_court_circuit_of_confinement_first",
                     "core_based_statistical_area_first",
                     "core_based_statistical_area_code_first",
                     "detention_facility_code_first",   # same as detention_facility_first, unlumped
                     "entry_date", "stay_book_in_date_time", "in_short_window")))   # keep the levels you chose
}

train <- add_location_and_dates(train)
valid <- add_location_and_dates(valid)
test  <- add_location_and_dates(test)
train |> count(detention_facility_first, sort = TRUE) |> print(n = 15)
