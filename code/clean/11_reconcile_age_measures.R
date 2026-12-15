# If stay_vs_birth >= age_agree_threshold, coalesce and add age_at_stint... and birth_year to cols_to_drop. Otherwise drop nothing and warning().

age_check <- stays |>
  mutate(age_per_birth_year = year(stay_book_in_date_time) - birth_year) |>
  summarise(
    stay_vs_stint  = mean(age_at_stay_book_in_approximate == age_at_stint_book_in_approximate, na.rm = TRUE),
    stay_vs_birth  = mean(abs(age_at_stay_book_in_approximate - age_per_birth_year) <= 1, na.rm = TRUE),
    stint_vs_birth = mean(abs(age_at_stint_book_in_approximate - age_per_birth_year) <= 1, na.rm = TRUE),
    pct_na_stay    = mean(is.na(age_at_stay_book_in_approximate)),
    pct_na_birth   = mean(is.na(birth_year))
  )
age_check
# note: age computed from birth year is consistently off by 1 whenever the birthday falls after the book-in date

# logic: If they agree, keep `age_at_stay_book_in_approximate`: it's measured at the start of the stay, which is the unit of this dataset. If it is missing more often than `birth_year`, fill it from birth year first:

age_ok <- age_check$stay_vs_birth >= age_agree_threshold
if (!age_ok) warning("Age columns disagree; keeping all three")

fill_age <- function(df, age_col, date_col) {
  mutate(df, "{age_col}" := coalesce(.data[[age_col]], year(.data[[date_col]]) - birth_year))
}
stays  <- fill_age(stays,  "age_at_stay_book_in_approximate",  "stay_book_in_date_time")
stints <- fill_age(stints, "age_at_stint_book_in_approximate", "book_in_date_time")

age_drop_stays  <- if (age_ok) c("age_at_stint_book_in_approximate", "birth_year") else character()
age_drop_stints <- if (age_ok) c("age_at_stay_book_in_approximate",  "birth_year") else character()
