stays <- stays |>
  add_charge_group() |>
  add_msc_group() |>
  mutate(across(where(is.character) & !any_of(keep_as_character), as.factor))

stints <- stints |>
  add_charge_group() |>
  add_msc_group() |>
  mutate(across(where(is.character) & !any_of(keep_as_character), as.factor))
