window               <- params$window
dev_mode             <- params$dev_mode
data_dir <- "data/full"
suffix               <- if (dev_mode) "_dev" else ""
hub_change_threshold <- 0.05    # if fewer than 5% of stays change, hubs count as transfers
follow_up_quantile   <- 0.90    # follow-up long enough to see 90% of the returns that happen
lump_min             <- 30      # facilities with fewer training stays become "Other facility"
test_share           <- 0.30    # last 30% of short-window book-ins (same test period in both windows)
validation_share     <- 0.20    # last 20% of the remaining short-window book-ins
auc_tolerance        <- 0.005   # use imputed data if its validation AUC >= complete-case AUC - 0.005
cc_max_na            <- 0.50    # complete-case model uses predictors with at most 50% missing
min_cc_rows          <- 200     # minimum complete validation rows for a fair comparison ...
min_cc_pos           <- 20      # ... and minimum positives among them
set.seed(2026)
stopifnot(window %in% c("long", "short"))
