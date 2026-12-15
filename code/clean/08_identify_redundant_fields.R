# all diagnostics in a single function. Run on stints and stays separately because a column that's constant in stays isn't necessarily constant in stints.
find_redundant <- function(df) {

  cols <- names(df)

  # Column profile: type, share missing, number of distinct values
  col_profile <- tibble(
    col      = cols,
    type     = map_chr(df, \(x) class(x)[1]),
    pct_na   = map_dbl(df, \(x) mean(is.na(x))),
    n_unique = map_int(df, \(x) n_distinct(x, na.rm = TRUE))
  ) |>
    arrange(n_unique, desc(pct_na))

  constant_cols <- col_profile |> filter(n_unique <= 1) |> pull(col)

  # Identical columns (all values identical, NAs included)
  identical_pairs <- expand_grid(a = cols, b = cols) |>
    filter(a < b) |>
    filter(map2_lgl(a, b, \(x, y) identical(df[[x]], df[[y]])))

  # One-way dependencies
  determines <- function(df, a, b, min_avg_group = 5) {
    ok <- !is.na(df[[a]]) & !is.na(df[[b]])
    if (!any(ok)) return(NA)
    key <- df[[a]][ok]
    if (length(key)/n_distinct(key)<min_avg_group) return(NA)
    value <- df[[b]][ok]
    all(value==value[match(key,key)])







  }

  low_card <- col_profile |>
    filter(n_unique > 1, n_unique < 0.5 * nrow(df)) |>
    pull(col)

  # search on a sample first then re-check finds on the full data
  original_frame <- df
  df <- map(df, function(x) {z <- match(x,unique(x)); z[is.na(x)] <- NA_integer_; z}) |> as_tibble()
  names(df) <- cols
  fd_df <- if (nrow(df) > fd_sample_n) slice_sample(df, n = fd_sample_n) else df
  fd_all <- expand_grid(a = low_card, b = setdiff(low_card, constant_cols)) |>
    filter(a != b) |>
    mutate(a_determines_b = map2_lgl(a, b, \(x, y) determines(fd_df, x, y, min_avg_group))) |>
    filter(a_determines_b %in% TRUE)
  if (nrow(fd_df) < nrow(df)) {
    fd_all <- fd_all |> filter(map2_lgl(a, b, \(x, y) isTRUE(determines(df, x, y, min_avg_group))))
  }
  fd_all <- fd_all |> select(a, b)

  fd <- fd_all |>
    mutate(two_way = paste(b, a) %in% paste(a, b)) |>
    filter(!two_way | a < b)             # list each two-way pair once

  # identical pairs: drop b, unless b must be kept, then drop a
  ident_drop <- with(identical_pairs, if_else(b %in% keep_always, a, b))

  # two-way pairs in location columns: drop "code" column, otherwise b; only if no information is lost
  two_way_drop <- fd |>
    filter(two_way) |>
    mutate(drop = if_else(str_detect(a, "code") & !str_detect(b, "code"), a, b),
           keep = if_else(drop == a, b, a)) |>
    filter(map2_lgl(keep, drop, \(k, d) !any(is.na(df[[k]]) & !is.na(df[[d]])))) |>
    pull(drop)

  list(profile = col_profile, constant_cols = constant_cols,
       identical_pairs = identical_pairs, fd = fd,
       fd_combo = find_combo_dependencies(df, low_card, constant_cols, fd_all, min_avg_group, fd_sample_n),
       lin_deps = find_linear_dependencies(original_frame, lin_max_na, fd_sample_n),
       cols_to_drop = setdiff(unique(c(constant_cols, ident_drop, two_way_drop)), keep_always))
}

log_step("Stay dependency checks")
redundant_stays <- find_redundant(stays)
saveRDS(redundant_stays,"data/full/diagnostic_stays.rds")
invisible(gc())
log_step("Stint dependency checks")
redundant_stints <- find_redundant(stints)
saveRDS(redundant_stints,"data/full/diagnostic_stints.rds")
invisible(gc())

redundant_stays$profile |> print(n = Inf)
redundant_stays$identical_pairs

# drop whichever column of the pair has a name matching "code"; otherwise drop b
redundant_stays$fd |> filter(two_way)    # TRULY REDUNDANT: same information, keep one

redundant_stays$fd |> filter(!two_way) |> print(n = Inf)   # hierarchies: keep all here, note them for the analyses

nrow(redundant_stays$fd_combo) # A + B -> C: report (cleaning_report.rds)
redundant_stays$fd_combo |> print(n = 30) # most are nearly-empty columns, where few rows have all three values
redundant_stays$lin_deps # exact linear combinations

redundant_stays$cols_to_drop
redundant_stints$cols_to_drop
