# variables with very many levels: candidates for lumping in the analyses
stays |>
  select(where(is.factor)) |>
  summarise(across(everything(), nlevels)) |>
  pivot_longer(everything(), names_to = "variable", values_to = "n_levels") |>
  arrange(desc(n_levels)) |>
  print(n = Inf)
