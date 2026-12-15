imputed_num <- num_cols[map_lgl(num_cols, \(x) anyNA(train[[x]]))]
imputation_check <- map(imputed_num, \(x) tibble(
  variable        = x,
  pct_missing     = mean(is.na(train[[x]])),
  observed_mean   = mean(train[[x]], na.rm = TRUE),
  imputed_mean    = mean(train_impute[[x]]),
  observed_sd     = sd(train[[x]], na.rm = TRUE),
  imputed_sd      = sd(train_impute[[x]]),
  observed_median = median(train[[x]], na.rm = TRUE))) |>
  list_rbind()
imputation_check

# categorical predictors: share of the new "Missing" level
train_impute |>
  select(where(is.factor)) |>
  summarise(across(everything(), \(x) mean(x == "Missing"))) |>
  pivot_longer(everything(), names_to = "variable", values_to = "share_missing") |>
  filter(share_missing > 0) |>
  arrange(desc(share_missing))
