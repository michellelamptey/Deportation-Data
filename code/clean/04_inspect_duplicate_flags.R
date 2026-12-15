stints |> count(duplicate_drop_row, duplicate_likely, duplicate_likely_sameday)

stints <- stints |>
  filter(!if_any(c(
    duplicate_drop_row,
    duplicate_likely,
    duplicate_likely_sameday),
    \(x) coalesce(x, FALSE)))
# NOTE: These duplicate flags only exist in the detention stints dataset, NOT detention stays

log_rows("dedupe stints")
