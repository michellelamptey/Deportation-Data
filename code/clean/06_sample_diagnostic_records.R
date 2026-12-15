# Filter first, then sample. The filters are cheap, and this way the dev sample comes from the same population as the final run.
# Sample stays by ID, then keep the stints belonging to those stays.
if (dev_mode) {
  keep_ids <- sample(unique(stays$stay_ID), min(dev_n_stays, nrow(stays)))
  stays  <- filter(stays,  stay_ID %in% keep_ids)
  stints <- semi_join(stints, stays, by = "stay_ID")
  log_rows("dev sample")
}
