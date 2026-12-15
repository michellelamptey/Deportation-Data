# Short names used below are one-to-one with the fields in paths.R and
# label_engine.R. Each stay has one admission, with zero or more transfers.
get_rows <- function(target, paths) {
  if (target == "direct") {
    con <- DBI::dbConnect(duckdb::duckdb(),bigint="numeric")
    on.exit(DBI::dbDisconnect(con,shutdown=TRUE))
    DBI::dbExecute(con,"SET memory_limit='4GB'")
    DBI::dbExecute(con,"SET threads=5")
    # Prior moves count only confirmed transfers at or before the current visit.
    z <- DBI::dbGetQuery(con, "
      SELECT person_id AS person, stay_id AS stay, arrived_at AS arrival,
        stay_start AS admission, origin_code AS origin, destination_code AS destination,
        origin_code||'>'||destination_code AS route, origin_departed_at AS from_time,
        direct_return AS outcome, CASE WHEN direct_return IS NOT NULL THEN
          coalesce(next_arrived_at,departed_at) END AS known,
        row_number() OVER chain - 1 AS prior_moves,
        row_number() OVER (PARTITION BY stay_id,destination_code ORDER BY visit_number)-1 AS prior_destination,
        row_number() OVER (PARTITION BY stay_id,origin_code,destination_code ORDER BY visit_number)-1 AS prior_route,
        epoch(arrived_at - lag(arrived_at) OVER chain)/86400 AS elapsed_move
      FROM read_parquet('data/full/direct_return_long/ice_direct_return_labels.parquet')
      WHERE inbound_status='confirmed'
      WINDOW chain AS (PARTITION BY stay_id ORDER BY visit_number)
      ORDER BY stay_id,visit_number") |>
      as_tibble() |> rename(when=arrival,begin=admission) |>
      mutate(across(where(is.POSIXct), ~with_tz(.x,"UTC")))
    expected <- readRDS("data/full/history_long.rds")$label_counts
    stopifnot(sum(!is.na(z$outcome))==expected$resolved,
      sum(z$outcome,na.rm=TRUE)==expected$positives,all(z$when<=z$known,na.rm=TRUE),
      all(z$when>=z$begin),all(z$when>=z$from_time))
    return(z)
  }
  if (target=="center_start") {
    centers <- readRDS("data/full/center_paths.rds")
    stopifnot(identical(paths$stay,centers$stay))
    paths <- paths |> mutate(back_at=centers$back_center) |> filter(centers$eligible)
  }
  replay <- target %in% c("supplied","supplied_features")
  event <- switch(target, center_start=, start=paths$back_at, all_codes=paths$any_at, paths$repeat_at)
  z <- paths |>
    mutate(supported=!is.na(event) & (is.na(last_reliable) | event < last_reliable),
      known=case_when(supported ~ event, verified_exit & !interrupted ~ end),
      outcome=if (replay) !is.na(event) else if_else(is.na(known),NA,supported)) |>
    filter(if (replay) partition!="later" else exact) |>
    transmute(person,stay,partition,when=begin,origin,outcome,known)
  stopifnot(all(z$when<=z$known,na.rm=TRUE))
  if (target == "supplied_features") {
    history <- readRDS("data/full/history_long.rds")$stay_features |>
      select(stay=stay_id,asof_rate,origin_rate,destination_rate,book_in_hour,
             book_in_weekday,calendar_day,origin_labels,destination_labels,destination_arrivals_30d)
    z <- left_join(z,history,by="stay",relationship="one-to-one")
  }
  z
}
load_cohorts <- function(target) {
  paths <- readRDS("data/full/paths.rds")
  # Exclude the last, potentially partial, day in all prospective evaluations.
  boundary <- floor_date(max(paths$last_at,na.rm=TRUE),"day")
  test_start <- min(paths$begin[paths$partition=="test"])
  entry_end <- min(paths$begin[paths$partition=="later"])
  list(rows=set_names(list(get_rows(target,paths)),target),paths=paths,
       test_start=test_start,entry_end=entry_end,boundary=boundary)
}
