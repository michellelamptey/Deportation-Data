# confirm the pattern before recoding: NA threat level should line up with no conviction
stays |> count(conviction, is.na(case_threat_level))

mismatch <- mean(is.na(stays$case_threat_level) != (stays$msc_group == "No conviction recorded"))
mismatch
if (mismatch > 0) warning(sprintf("%.1f%% of rows break the threat-level / no-conviction pattern", 100 * mismatch))

add_structural_levels <- function(df) {
  df |>
    mutate(case_threat_level = case_threat_level |>
             as.character() |>
             replace_na("No conviction") |>
             factor() |>
             fct_relevel("No conviction"))
}

stays <- add_structural_levels(stays)
stints <- add_structural_levels(stints)

# real missingness after the structural recode
missing_summary_after <- tibble(
  variable       = names(stays),
  number_missing = colSums(is.na(stays)),
  prop_missing   = colMeans(is.na(stays))
) |>
  mutate(flagged = prop_missing > flag_na_threshold) |>
  filter(number_missing > 0) |>
  arrange(desc(prop_missing))

missing_summary_after |> print(n = Inf)
