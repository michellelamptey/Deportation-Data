na_cols <- names(stays)[map_lgl(stays, anyNA)]

na_groups <- tibble(
  col       = na_cols,
  n_missing = map_int(na_cols, \(x) sum(is.na(stays[[x]]))),
  pattern   = map_chr(na_cols, \(x) rlang::hash(is.na(stays[[x]])))
) |>
  group_by(pattern) |>
  filter(n() > 1) |>
  summarise(n_missing = first(n_missing),
            columns   = paste(col, collapse = ", "),
            .groups   = "drop") |>
  select(-pattern) |>
  arrange(desc(n_missing))

na_groups
