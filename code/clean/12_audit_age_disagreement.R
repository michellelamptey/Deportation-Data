# EXAMPLE: when age_stay != age_stint != birth_year
# DIAGNOSIS THE DEPTH OF THE ISSUE:
# age_at_stint_book_in_approximate 40
# age_at_stay_book_in_approximate 25
# birth_year 1986
stays |> mutate(
  age_per_birth_year = year(stay_book_in_date_time) - birth_year, # each stay's own book-in year
  appox_age_vars_match = if_else(
    age_at_stay_book_in_approximate == age_at_stint_book_in_approximate,
    TRUE, FALSE),
  birth_stay_vars_match = if_else(
    age_at_stay_book_in_approximate == age_per_birth_year,
    TRUE, FALSE),
  birth_stint_vars_match = if_else(
    age_per_birth_year == age_at_stint_book_in_approximate,
    TRUE, FALSE),
  all_three_age_vars_match = if_else(
    age_at_stay_book_in_approximate == age_at_stint_book_in_approximate &
      age_at_stay_book_in_approximate == age_per_birth_year,
    TRUE, FALSE),
  any_two_age_vars_match = if_else(
    age_at_stay_book_in_approximate == age_at_stint_book_in_approximate |
      age_at_stay_book_in_approximate == age_per_birth_year |
      age_at_stint_book_in_approximate == age_per_birth_year,
    TRUE, FALSE),
  birth_stint_vars_difference =
    age_per_birth_year - age_at_stint_book_in_approximate) |>
  select(
    age_at_stay_book_in_approximate,
    age_at_stint_book_in_approximate,
    age_per_birth_year,
    birth_stint_vars_difference,
    birth_stay_vars_match,
    birth_stint_vars_match,
    appox_age_vars_match,
    any_two_age_vars_match,
    all_three_age_vars_match
  ) |> colMeans(na.rm = TRUE)
# this shows how often the birth year matches (or is very close), which decides whether two of these variables can be dropped (Step 3)

print(age_check)
