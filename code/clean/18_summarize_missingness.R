missing_summary <- tibble(
  variable       = names(stays),
  number_missing = colSums(is.na(stays)),
  prop_missing   = colMeans(is.na(stays))
) |>
  mutate(flagged = prop_missing > flag_na_threshold) |>
  filter(number_missing > 0) |>
  arrange(desc(prop_missing))

missing_summary |> print(n = Inf)
