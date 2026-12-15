# ingest.R runs before knitting and applies these same date limits while reading all six files.
stopifnot(!dev_mode)
info <- readRDS("data/full/ingest.rds")
most_recent_date <- info$extract_date
stays <- readRDS("data/full/window_stays.rds")
stints <- map(sprintf("data/full/window_stints_%02d.rds",1:4),readRDS) |> list_rbind()
stopifnot(min(as.Date(stays$stay_book_in_date_time)) >= window_start,
          max(as.Date(stays$stay_book_in_date_time)) <= most_recent_date - recent_cutoff_days)
row_log <- tibble(step="loaded",n_stays=info$raw,n_stints=sum(info$counts$raw))
log_rows <- function(step) {
  row_log <<- bind_rows(row_log, tibble(step=step,n_stays=nrow(stays),n_stints=nrow(stints)))
}
log_rows("time window (long)")
print(row_log)
count(stays,in_short_window)
invisible(gc())
