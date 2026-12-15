# history.R runs the original DuckDB checks and queries in a separate R session.
# Check the row keys, past-only outcomes, and counts again before fitting.
source("code/full/load_label_queries.R",local=TRUE)
history <- readRDS(file.path(data_dir,paste0("history_",window,".rds")))
label_summary <- history$label_summary
label_counts <- history$label_counts
stay_features <- history$stay_features
print(label_summary)
stopifnot(history$conflicts==0L)

# load_stage() checks at the stay level
history_checks <- tibble(
  check = c("one row per stay",
            "every stay has history features",
            "feature_day is the book-in date",
            "outcome history strictly before book-in",
            "rates finite and in [0, 1]",
            "counts finite and >= 0",
            "returns <= labels (origin, destination)"),
  passed = c(!anyDuplicated(stay_features$stay_id),
             setequal(stay_features$stay_id, stays$stay_ID),
             all(as_date(stay_features$feature_day) == as_date(stay_features$stay_start)),
             all(is.na(stay_features$latest_history_day) |
                   stay_features$latest_history_day < stay_features$feature_day),
             all(map_lgl(RATE_COLS, \(x) all(is.finite(stay_features[[x]]) & between(stay_features[[x]], 0, 1)))),
             all(map_lgl(COUNT_COLS, \(x) all(is.finite(stay_features[[x]]) & stay_features[[x]] >= 0))),
             all(stay_features$origin_returns <= stay_features$origin_labels &
                   stay_features$destination_returns <= stay_features$destination_labels)))
history_checks
stopifnot(all(history_checks$passed))
write_csv(history_checks,file.path("outputs/full",paste0("history_checks_",window,".csv")))
stay_features |> select(all_of(HISTORY_FEATURES)) |> summary()

stays <- stays |>
  left_join(stay_features |> select(stay_id, all_of(HISTORY_FEATURES)), by = c("stay_ID" = "stay_id"))
