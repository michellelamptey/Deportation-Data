dev_mode            <- params$dev_mode   # FALSE for the final run
dev_n_stays         <- 5000
window_start        <- ymd("2022-10-01") # long window (his calendar start)
short_window_start  <- ymd("2025-01-20") # short window (Trump's second inauguration)
recent_cutoff_days  <- 30
min_avg_group       <- 5           # for determines()
fd_sample_n         <- 20000       # rows used to search for dependencies; any finds are re-checked on the full data
lin_max_na          <- 0.20        # linear check only uses numeric columns with at most this share missing
vif_min_observed    <- 0.70        # VIF block only uses columns that are at least 70% observed
age_agree_threshold <- 0.95        # min share agreeing before dropping 2 of the 3 age columns
max_other_share     <- 0.05        # warn if more than this lands in "Other" after collapsing
flag_na_threshold   <- 0.50        # flag in the missingness table only, no drop
data_dir <- "data/full"
na_strings          <- c("", "NA", "N/A", "Unknown", "MISSING", "-")
keep_always         <- c("stay_book_in_date_time", "detention_facility_codes_all",
                         "stay_ID", "unique_identifier", "stint_ID", "in_short_window",
                         # columns the history-rate SQL in the processing document reads
                         "detention_facility_code", "detention_facility_code_first",
                         "book_in_date_time", "book_out_date_time", "stay_book_out_date_time",
                         "detention_release_reason", "stay_release_reason", "stay_release_reason_simple",
                         "n_stints", "duplicate_drop_row",
                         "file_original", "sheet_original", "row_original")
# never turned into factors
keep_as_character   <- c("stay_ID", "unique_identifier", "stint_ID", "detention_facility_codes_all",
                         "file_original", "sheet_original")
set.seed(2026)
