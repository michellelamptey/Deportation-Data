# identify how many unique values each character variable takes on to determine if any should *NOT* be coded as factors
stays |> select(where(is.character)) |> summarise(across(everything(), n_distinct)) |> t()

# notable character variables with a ton of factor levels are those related to crime (charge, release reason, conviction), and location (facilities, city, state, county, court district and circuit)

# diagnose why there are so many levels:
stays |> pull(final_charge) |> table() |> sort()

stays |> pull(msc_charge) |> table() |> sort()
sum(is.na(stays$msc_charge))
sum(!is.na(stays$msc_charge))

stays |> pull(stay_release_reason) |> table() |> sort()
# collapse into fewer groups
# order of recognition; order of humanitarian

stays |> pull(most_serious_conviction_code) |> table() |> sort()
# msc_charge is equivalent to most_serious_conviction_code
# drop most_serious_conviction_code (done automatically by the two-way rule in Step 3)

stays |> pull(case_category) |> table() |> sort()

# LOCATION VARIABLES
# location vars become dummy variables / lumped factors / multilevel groups in the processing document (a modeling choice)

glimpse(stays)
