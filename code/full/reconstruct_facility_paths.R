# Build the transfer analysis fields after the same window, key and duplicate
# rules as cleaning. Charge and demographic recodes do not enter these paths.
source("code/full/initialize_analysis.R")
stays <- readRDS("data/full/window_stays.rds") |>
  select(stay_ID,unique_identifier,stay_book_in_date_time,stay_book_out_date_time,
         stay_release_reason,stay_release_reason_simple,n_stints,n_stays,in_short_window,
         detention_facility_codes_all,detention_facility_code_first,detention_facility_code_last)
retained <- function(path) {
  readRDS(path) |>
    filter(!if_any(c(duplicate_drop_row,duplicate_likely,duplicate_likely_sameday), ~coalesce(.x,FALSE))) |>
    select(stay_ID,unique_identifier,stint_ID,detention_facility_code,
           book_in_date_time,book_out_date_time,stay_book_in_date_time,stay_book_out_date_time,
           detention_release_reason,duplicate_drop_row,file_original,sheet_original,row_original)
}
stints <- map(sprintf("data/full/window_stints_%02d.rds",1:4),retained) |> list_rbind()
fix_end <- function(x) mutate(x,stay_book_out_date_time=if_else(
  stay_book_out_date_time < stay_book_in_date_time,NA,stay_book_out_date_time))
stays <- fix_end(stays)
stints <- fix_end(stints)
stopifnot(all(tabulate(match(stints$stay_ID,stays$stay_ID),nbins=nrow(stays))==stays$n_stints))
saveRDS(stints,"data/full/stint_keys.rds",compress=FALSE)
log_step("Ordering all cleaned facility paths")
# Use a numeric key for the stay during sorting and map it back afterward.
slots <- stints |> transmute(idx=match(stay_ID,stays$stay_ID), code=detention_facility_code,
  enter=book_in_date_time,leave=book_out_date_time,reason=detention_release_reason) |>
  arrange(idx,enter)
rm(stints)
invisible(gc())
first <- !duplicated(slots$idx)
last <- !duplicated(slots$idx,fromLast=TRUE)
stopifnot(all(slots$idx[first]==seq_len(nrow(stays))))
# A return requires a different intervening code. Filtering the hub codes
# comes first, so a hold-only detour is not counted in the no-hub definition.
visits <- function(slots) {
  slots |> filter(!coalesce(idx==lag(idx) & code==lag(code),FALSE)) |>
    mutate(position=row_number()-match(idx,idx)+1L,
      repeated=duplicated(pick(idx,code)))
}
all_visits <- visits(slots)
no_hubs <- visits(filter(slots,!str_detect(code,"HOLD|HUB")))
first_repeat <- function(x) {
  m <- filter(x,repeated)
  m$enter[match(seq_len(nrow(stays)),m$idx)]
}
# Keep uncertainty explicit for the additional forecasts. The colleague's
# original label is independently preserved, including its treatment of ties.
previous <- lag(slots$leave)
issue <- duplicated(slots[c("idx","enter")]) | (!first & (is.na(previous) |
  coalesce(previous>slots$enter,FALSE) | (slots$code!=lag(slots$code) &
  !lag(slots$reason) %in% "Transferred"))) | coalesce(slots$leave<slots$enter,FALSE) |
  slots$enter < stays$stay_book_in_date_time[slots$idx] |
  coalesce(slots$leave>stays$stay_book_out_date_time[slots$idx],FALSE)
issue_rows <- which(issue)
issues <- slots$enter[issue_rows][match(seq_len(nrow(stays)),slots$idx[issue_rows])]
overlaps <- unique(slots$idx[duplicated(slots[c("idx","enter")])])
start_matches <- filter(all_visits,position>1L,code==slots$code[first][idx])
first_back <- match(seq_len(nrow(stays)),start_matches$idx)
paths <- stays |>
  transmute(stay=stay_ID, person=unique_identifier, begin=stay_book_in_date_time,
    end=stay_book_out_date_time, short=in_short_window, reported=n_stays,
    origin=slots$code[first], terminal=slots$code[last], first_at=slots$enter[first],
    last_at=slots$leave[last], exact=begin==first_at & !row_number()%in%overlaps,
    tied_book_ins=row_number()%in%overlaps,
    verified_exit=coalesce(last_at==end & slots$reason[last]==stay_release_reason &
      stay_release_reason_simple %in% c("Released","Deported"),FALSE),
    ever_transferred=seq_len(nrow(stays)) %in% all_visits$idx[all_visits$position>1L],
    any_at=first_repeat(all_visits), nohub_at=first_repeat(no_hubs),
    back_at=start_matches$enter[first_back], return_visit=start_matches$position[first_back],
    interrupted=!is.na(issues), last_reliable=pmin(issues,if_else(!verified_exit,last_at,as_datetime(NA)),na.rm=TRUE))
stopifnot(all(paths$begin<=paths$first_at),all(paths$back_at>=paths$begin,na.rm=TRUE))
# The first visible return and the hub decision use the short window in both runs.
recent <- filter(paths, short)
share <- mean(is.na(recent$any_at)!=is.na(recent$nohub_at))
choice <- if (share<0.05) "naive" else "nohub"
paths <- paths |> mutate(repeat_at=if (choice=="naive") any_at else nohub_at)
delay <- as.numeric(difftime(paths$repeat_at[paths$short],paths$begin[paths$short],units="days"))
follow <- ceiling(unname(quantile(delay,0.90,na.rm=TRUE)))
end_date <- readRDS("data/full/ingest.rds")$extract_date
eligible <- filter(paths,as.Date(begin)<=end_date-follow)
short_times <- eligible$begin[eligible$short]
cut <- unname(quantile(short_times,0.70,type=1))
val <- unname(quantile(short_times[short_times<=cut],0.80,type=1))
paths <- paths |> mutate(partition=case_when(as.Date(begin)>end_date-follow~"later",
  begin<=val~"train",begin<=cut~"valid",TRUE~"test"))
settings <- tibble(extract_date=end_date,short_stays=nrow(recent),
  changes=sum(is.na(recent$any_at)!=is.na(recent$nohub_at)),share_changed=share,
  hub_choice=choice,follow_days=follow,last_eligible=end_date-follow,
  training_through=val,validation_through=cut)
write_csv(settings,"outputs/full/definition.csv")
write_csv(paths |> summarise(stays=n(),people=n_distinct(person),exact_starts=sum(exact),
  any_revisit=sum(!is.na(any_at)),no_hub=sum(!is.na(nohub_at)),selected=sum(!is.na(repeat_at)),
  .by=c(partition,short)), "outputs/full/partitions.csv")
print(settings,width=Inf)
saveRDS(paths,"data/full/paths.rds",compress=FALSE)
saveRDS(stays,"data/full/stay_keys.rds",compress=FALSE)
log_step("Paths saved")
