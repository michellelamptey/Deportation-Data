suffix <- if (dev_mode) "_dev" else ""

log_rows("cleaned")
write_csv(row_log,"outputs/full/cleaning_counts.csv")
log_step("Saving the full cleaned files")
row_log

saveRDS(list(row_log = row_log, missing_summary = missing_summary,
             missing_summary_after = missing_summary_after, na_groups = na_groups,
             stays_stints_check = stays_stints_check, age_check = age_check,
             redundant_stays = redundant_stays, redundant_stints = redundant_stints,
             vif = vif_table, aliased_terms = aliased_terms,
             extract_date = most_recent_date, window_start = window_start,
             short_window_start = short_window_start, recent_cutoff_days = recent_cutoff_days,
             dev_mode = dev_mode),
        file.path(data_dir, paste0("cleaning_report", suffix, ".rds")))

saveRDS(stays, file.path(data_dir,"stays_clean.rds"),compress=FALSE)
saveRDS(stints, file.path(data_dir,"stints_clean.rds"),compress=FALSE)
log_step("Cleaned tables saved")


sessionInfo()
