# logical predictors become 0/1 so they are imputed like the other numbers
prep_logicals <- function(df) mutate(df, across(where(is.logical) & !any_of("circular_transfer"), as.numeric))
train <- prep_logicals(train)
valid <- prep_logicals(valid)
test  <- prep_logicals(test)

num_cols <- train |> select(where(is.numeric)) |> names()
train_medians <- train |> summarise(across(all_of(num_cols), \(x) median(x, na.rm = TRUE)))

impute_with <- function(df, medians) {
  df |>
    mutate(across(all_of(num_cols), list(missing = is.na), .names = "{.col}_missing")) |>
    mutate(across(all_of(num_cols), \(x) replace_na(x, medians[[cur_column()]]))) |>
    mutate(across(where(is.factor), \(x) fct_na_value_to_level(x, "Missing")))
}

train_impute <- impute_with(train, train_medians)
valid_impute <- impute_with(valid, train_medians)    # validation uses TRAINING medians
test_impute  <- impute_with(test,  train_medians)    # test uses TRAINING medians
