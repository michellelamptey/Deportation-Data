# Compare the source fields directly, retaining a separate count for every check.
link <- match(stints$stay_ID, stays$stay_ID)
sizes <- tabulate(link, nbins = nrow(stays))
stopifnot(!anyNA(link), !anyNA(stints$unique_identifier), !anyNA(stints$stay_book_in_date_time))
stays_stints_check <- tibble(
  check = c("stay keys repeated", "stay has no stints", "unlinked stints",
            "retained stints != n_stints", "person differs", "stay start differs", "missing arrival or code"),
  n_failing = c(sum(duplicated(stays$stay_ID)),sum(sizes==0),sum(is.na(link)),
    sum(sizes!=stays$n_stints),sum(stints$unique_identifier!=stays$unique_identifier[link]),
    sum(stints$stay_book_in_date_time!=stays$stay_book_in_date_time[link]),
    sum(is.na(stints$book_in_date_time)|is.na(stints$detention_facility_code))))
write_csv(stays_stints_check,"outputs/full/link_checks.csv")
print(stays_stints_check)
stopifnot(all(stays_stints_check$n_failing==0))
rm(link,sizes)
invisible(gc())
































stays_stints_check

if (any(stays_stints_check$n_failing > 0)) warning("Stays and stints do not fully reconcile; the history-rate SQL in the processing document will stop on this")
