leaky_cols <- c(
  "detention_facility_codes_all", "facility_seq", "facility_seq_nohub", "facility_seq_string",
  "ever_transferred", "circular_naive", "circular_nohub", "circular_naive_string", "tied_book_ins",
  "n_stints", "n_stays", "stay_length_days",
  "departed_date", "departure_country",
  "bond_posted_amount", "bond_posted_date", "initial_bond_set_amount",
  "final_order_date", "final_order_yes_no", "case_status",
  "unique_identifier",          # an ID, not a predictor
  "book_in_date_time_first"     # the book-in time again (date features come from stay_book_in_date_time)
)

stays_model <- stays |>
  select(-any_of(leaky_cols),
         -ends_with("_last"), -ends_with("_longest"),
         -contains("release"), -contains("book_out"))

# check what is left: every remaining column should be known at book-in
names(stays_model)

known_at_book_in <- c(
  # key, outcome, split
  "stay_ID", "circular_transfer", "stay_book_in_date_time", "in_short_window",
  # person and case
  "birth_year", "age_at_stay_book_in_approximate", "age_at_stint_book_in_approximate",
  "gender", "marital_status", "religion", "ethnicity", "citizenship_country",
  "entry_date", "entry_status", "book_in_criminality", "case_category", "case_threat_level",
  "felon", "final_charge", "charge_group", "final_program", "apprehension_final_program_group",
  "msc_charge", "most_serious_conviction_code", "msc_group", "conviction", "final_order_before_book_in",
  # first facility and its location
  "detention_facility_first", "detention_facility_code_first", "city_first", "state_first", "county_first",
  "core_based_statistical_area_first", "core_based_statistical_area_code_first",
  "core_based_statistical_area_type_first", "federal_court_district_of_confinement_first",
  "federal_court_circuit_of_confinement_first",
  # history-based rates (Step 2.1)
  HISTORY_FEATURES)
rm(stays)
invisible(gc())
unexpected <- setdiff(names(stays_model), known_at_book_in)
unexpected
stopifnot(length(unexpected) == 0)   # a new column has to be classified as leaky or known at book-in first
