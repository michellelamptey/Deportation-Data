# the drop lists come from find_redundant() (Step 2.6) and the age rule (Step 2.9):
# e.g. most_serious_conviction_code (two-way with msc_charge), age_at_stint_book_in_approximate and birth_year (same quantity as age_at_stay)

stays  <- select(stays,  -any_of(c(redundant_stays$cols_to_drop,  age_drop_stays)))
stints <- select(stints, -any_of(c(redundant_stints$cols_to_drop, age_drop_stints)))

c(redundant_stays$cols_to_drop, age_drop_stays)
c(redundant_stints$cols_to_drop, age_drop_stints)
