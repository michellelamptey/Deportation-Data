split_codes <- function(x) map(str_split(x, ";"), \(v) str_trim(v[v != ""]))

is_circular <- function(codes) any(duplicated(rle(codes)$values))

# paths.R builds both sequences on the deduplicated records in booking order.
paths <- readRDS("data/full/paths.rds")
if (window=="short") paths <- filter(paths,short)
stopifnot(identical(stays$stay_ID,paths$stay),identical(stays$stay_book_in_date_time,paths$begin))
hold_hub_pattern <- "HOLD|HUB"
stays <- stays |> mutate(circular_naive=!is.na(paths$any_at),
   circular_nohub=!is.na(paths$nohub_at), tied_book_ins=paths$tied_book_ins,
   ever_transferred=paths$ever_transferred)
# Check the alternate string representation in batches, preserving all rows.
check_string <- function(x) {
  # Trim all facility strings in a batch to avoid individual regex calls.
  pieces <- str_split(x, fixed(";"))
  ids <- rep.int(seq_along(x),lengths(pieces))
  code <- str_trim(unlist(pieces,use.names=FALSE))
  take <- !is.na(code) & code!=""
  ids <- ids[take]
  code <- code[take]
  first <- !coalesce(ids==lag(ids) & code==lag(code), FALSE)
  repeated <- duplicated(data.frame(id=ids[first],code=code[first]))
  seq_along(x) %in% ids[first][repeated]
}
stays$circular_naive_string <- unlist(map(split(stays$detention_facility_codes_all,
  ceiling(seq_len(nrow(stays))/30000)), check_string),use.names=FALSE)
print(count(stays,circular_naive,circular_naive_string))
print(count(stays,tied_book_ins))

# how much does the hub decision matter?
stays |> count(circular_naive, circular_nohub)

# decided on the short-window stays in both runs, so both windows use the same outcome definition
short <- filter(stays, in_short_window)
hub_share_changed <- mean(short$circular_naive != short$circular_nohub)
hub_choice <- if (hub_share_changed < hub_change_threshold) "naive" else "nohub"
c(share_changed = round(hub_share_changed, 4), choice = hub_choice)

stays <- stays |>
  mutate(
    circular_transfer = if (hub_choice == "naive") circular_naive else circular_nohub)

stays |> count(ever_transferred, circular_transfer)
