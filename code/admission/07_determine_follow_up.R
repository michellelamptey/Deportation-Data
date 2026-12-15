data_end <- report$extract_date   # the end of the extract via cleaning document
data_end

# how long into the stay do circular transfers become visible?
# (time from stay book-in to the book-in of the first stint that returns to an earlier facility)
days_to_return <- paths |> filter(short,!is.na(repeat_at)) |>
    transmute(d=as.numeric(difftime(repeat_at,begin,units="days")))
stopifnot(all(stays$circular_transfer==!is.na(paths$repeat_at)))

summary(days_to_return$d)
min_follow_up <- if (nrow(days_to_return) > 0) {
  days(ceiling(quantile(days_to_return$d, follow_up_quantile)))
} else days(report$recent_cutoff_days)   # no circular stays at all: fall back to the cleaning cutoff
min_follow_up

stays <- stays |>
  filter(as_date(stay_book_in_date_time) <= data_end - min_follow_up)
stopifnot(identical(stays$stay_ID,paths$stay[paths$partition!="later"]))
rm(paths,history,stay_features,short)
invisible(gc())
print(count(stays,circular_transfer))
