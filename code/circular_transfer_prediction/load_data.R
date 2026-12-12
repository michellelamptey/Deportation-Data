#!/usr/bin/env Rscript
# Native R loader for the historical ICE recorded-code prediction protocol.
#
# Install the loader's native R dependencies:
# install.packages(c("DBI", "duckdb", "digest"))
#
# Command-line examples:
# Rscript load_data.R --data-dir /project/data/processed --output-dir /project/features
# Rscript load_data.R --labels /project/ice_direct_return_labels.parquet --output-dir /project/features
# In Positron, source this file and use load_stage("/project/features", "final").
#
# Provenance: build_direct_return_labels.sql from ICE_Direct_Return_Labels.zip
# (saved 2026-12-05 UTC), build_features.sql and feature constants from
# ICE_Model_Tournament.zip (saved 2026-12-06 UTC). The original SQL is embedded.
# The R wrapper is a new implementation; it is not an archived R model fit.
# This script uses R, DBI, and DuckDB directly, with no Python bridge or subprocess.
#
# Recorded facility-code identity, unknown outcomes, historical splits, early
# fallback 0.062, and pooling strengths 5/20/20/10 are preserved. There is no fixed
# return horizon. No old ice_transfer.duckdb or physical-site repairs are used.
# January-June 2026 were already evaluated; new untouched model validation remained
# pending. Changed input counts do not transfer the old performance estimates.
# --strict-original adds the archived extract's count gates.

SEED <- 812L
THREADS <- 6L
EPS <- 1e-7
RATE_COLS <- c("asof_rate", "route_rate", "origin_rate", "destination_rate", "recent_route_rate")
TIME_COLS <- c("arrival_hour", "arrival_weekday", "arrival_month", "calendar_day")
COUNT_COLS <- c(
  "custody_days", "inbound_hours", "days_since_last_arrival", "days_since_last_destination",
  "prior_confirmed_arrivals_in_stay", "previous_confirmed_destinations",
  "previous_confirmed_same_route", "previous_person_arrivals", "route_arrivals_30d",
  "destination_arrivals_30d", "visit_number", "route_labels", "origin_labels",
  "destination_labels", "route_labels_90d"
)
FEATURES <- c(RATE_COLS, TIME_COLS, COUNT_COLS)
CODES <- c("origin_code", "destination_code", "route")
HISTORICAL_STAGES <- list(
  tune = c(freeze = "2025-07-01", end = "2025-10-01"),
  select = c(freeze = "2025-10-01", end = "2026-01-01"),
  final = c(freeze = "2026-01-01", end = "2026-07-01")
)
AUDIT_COLS <- c(
  "stage", "partition", "feature_day", "person_id", "stay_id", "stay_start",
  "arrived_at", "origin_departed_at", "direct_return", "resolved_at",
  "latest_history_day", "route_returns", "origin_returns", "destination_returns",
  "route_returns_90d"
)
ORIGINAL_LABEL_COUNTS <- c(arrivals = 1823112, resolved = 1736306, positives = 108103)
ORIGINAL_FINAL_COUNTS <- list(
  train = c(arrivals = 1179736, resolved = 1179736, positives = 73453),
  jan_mar = c(arrivals = 218876, resolved = 211085),
  apr_jun = c(arrivals = 231359, resolved = 213061)
)

LABEL_SQL <- r"---(.mode csv
-- Run from the project root with DuckDB. Set label_output_dir before loading to change the output directory.


CREATE TEMP TABLE source_stints AS
SELECT nullif(trim(stay_ID),'') AS stay_id,
       nullif(trim(unique_identifier),'') AS person_id,
       nullif(trim(stint_ID),'') AS stint_id,
       nullif(trim(detention_facility_code),'') AS code,
       try_cast(book_in_date_time AS TIMESTAMP) AS booked_in,
       try_cast(book_out_date_time AS TIMESTAMP) AS booked_out,
       try_cast(stay_book_in_date_time AS TIMESTAMP) AS source_stay_start,
       try_cast(stay_book_out_date_time AS TIMESTAMP) AS source_stay_end,
       nullif(lower(trim(detention_release_reason)),'') AS disposition,
       cast(coalesce(duplicate_drop_row,'false') AS BOOLEAN) AS drop_flag,
       file_original, sheet_original, row_original
FROM read_csv('data/processed/detention-stints-latest-*.csv', all_varchar=true, header=true, delim=',');

CREATE TEMP TABLE stays AS
SELECT nullif(trim(stay_ID),'') AS stay_id,
       nullif(trim(unique_identifier),'') AS person_id,
       try_cast(stay_book_in_date_time AS TIMESTAMP) AS stay_start,
       try_cast(stay_book_out_date_time AS TIMESTAMP) AS stay_end,
       nullif(lower(trim(stay_release_reason)),'') AS stay_disposition,
       nullif(lower(trim(stay_release_reason_simple)),'') AS simple_stay_disposition,
       cast(n_stints AS BIGINT) AS expected_stints
FROM read_csv('data/processed/detention-stays-latest_*.csv', all_varchar=true, header=true, delim=',');

-- An unplaced stint could change any sequence in its known stay. Abort for review.
SELECT CASE WHEN count(*)=0 THEN true ELSE error('A linkable row has no usable book-in or facility code') END AS checked
FROM source_stints WHERE stay_id IS NOT NULL AND NOT drop_flag AND (booked_in IS NULL OR code IS NULL);
SELECT CASE WHEN count(*)=count(DISTINCT stay_id) THEN true ELSE error('Stay keys are missing or repeated') END AS checked
FROM stays;

CREATE TEMP TABLE retained AS
SELECT * FROM source_stints
WHERE NOT drop_flag AND stay_id IS NOT NULL AND person_id IS NOT NULL;

WITH actual AS (
    SELECT stay_id, min(person_id) AS person_id, count(DISTINCT person_id) AS persons,
           min(source_stay_start) AS stay_start, count(DISTINCT source_stay_start) AS starts,
           count(*) AS n
    FROM retained GROUP BY stay_id
)
SELECT CASE WHEN count(*)=0 THEN true ELSE error('Retained stints do not reconcile to stays') END AS checked
FROM stays FULL JOIN actual USING(stay_id)
WHERE actual.n IS DISTINCT FROM stays.expected_stints
   OR persons IS DISTINCT FROM 1 OR starts IS DISTINCT FROM 1
   OR actual.person_id IS DISTINCT FROM stays.person_id OR actual.stay_start IS DISTINCT FROM stays.stay_start;

-- A group of simultaneous starts is kept as one unresolved block. No row-order tiebreaker.
CREATE TEMP TABLE start_groups AS
SELECT stay_id, booked_in, count(*) AS row_count,
       CASE WHEN count(*)=1 THEN min(code) END AS code,
       max(booked_out) AS group_bookout,
       CASE WHEN count(*)=1 THEN min(disposition) END AS disposition,
       CASE WHEN count(*)=1 THEN min(stint_id) END AS stint_id,
       CASE WHEN count(*)=1 THEN min(file_original) END AS original_file,
       CASE WHEN count(*)=1 THEN min(sheet_original) END AS original_sheet,
       CASE WHEN count(*)=1 THEN min(row_original) END AS original_row,
       bool_or(booked_out<booked_in OR booked_in<stay_start OR booked_in>stay_end
               OR booked_out>stay_end OR (source_stay_end IS NOT NULL AND source_stay_end IS DISTINCT FROM stay_end)) AS bad_bounds
FROM retained JOIN stays USING(stay_id)
GROUP BY stay_id, booked_in;

CREATE TEMP TABLE visits AS
WITH previous AS (
    SELECT *, lag(code) OVER times AS prev_code,
           lag(group_bookout) OVER times AS prev_bookout,
           lag(disposition) OVER times AS prev_disposition,
           max(group_bookout) OVER (times ROWS BETWEEN UNBOUNDED PRECEDING AND 1 PRECEDING) AS latest_earlier_bookout
    FROM start_groups WINDOW times AS(PARTITION BY stay_id ORDER BY booked_in)
), marked AS (
    SELECT *, row_count>1 OR coalesce(bad_bounds,false)
              OR coalesce(latest_earlier_bookout>booked_in,false) AS chronology_uncertain,
           CASE WHEN code IS NOT NULL AND code=prev_code THEN 0 ELSE 1 END AS new_visit
    FROM previous
), numbered AS (
    SELECT *, sum(new_visit) OVER (PARTITION BY stay_id ORDER BY booked_in ROWS UNBOUNDED PRECEDING)::BIGINT AS visit_number
    FROM marked
)
SELECT stay_id, visit_number, min(code) AS code, min(booked_in) AS arrived_at,
       first(group_bookout ORDER BY booked_in DESC) AS departed_at,
       first(disposition ORDER BY booked_in DESC) AS disposition,
       first(stint_id ORDER BY booked_in) AS arrival_stint_id,
       first(original_file ORDER BY booked_in) AS arrival_source_file,
       first(original_sheet ORDER BY booked_in) AS arrival_source_sheet,
       first(original_row ORDER BY booked_in) AS arrival_source_row,
       first(chronology_uncertain ORDER BY booked_in) AS arrival_order_uncertain,
       bool_or(chronology_uncertain OR (new_visit=0 AND
           (prev_bookout IS NULL OR coalesce(prev_disposition=stay_disposition,false)
            AND simple_stay_disposition IN ('released','deported')))) AS visit_order_uncertain,
       sum(row_count)::BIGINT AS visit_stint_rows
FROM numbered JOIN stays USING(stay_id)
GROUP BY stay_id, visit_number;

-- An inbound candidate is a recorded visit/block after the first. Its label is
-- unknown when the inbound move itself cannot be established.
CREATE TEMP TABLE assessed AS
WITH adjacent AS (
    SELECT *,
           lag(code) OVER chain AS origin_code,
           lag(departed_at) OVER chain AS origin_departed_at,
           lag(disposition) OVER chain AS origin_disposition,
           lag(visit_order_uncertain) OVER chain AS origin_order_uncertain,
           lead(visit_number) OVER chain AS next_visit_number,
           lead(code) OVER chain AS next_code,
           lead(arrived_at) OVER chain AS next_arrived_at,
           lead(arrival_order_uncertain) OVER chain AS next_order_uncertain
    FROM visits WINDOW chain AS(PARTITION BY stay_id ORDER BY visit_number)
), paths AS (
    SELECT adjacent.*, stays.person_id, stay_start, stay_end, stay_disposition, simple_stay_disposition,
           CASE
             WHEN origin_code IS NULL OR code IS NULL OR arrival_order_uncertain OR origin_order_uncertain
                  OR origin_departed_at>arrived_at THEN 'unknown_inbound_order'
             WHEN origin_departed_at IS NULL OR origin_disposition IS DISTINCT FROM 'transferred'
                  THEN 'unknown_inbound_transfer_evidence'
             ELSE 'confirmed'
           END AS inbound_status
    FROM adjacent JOIN stays USING(stay_id) WHERE visit_number>1
), classified AS (
    SELECT *, CASE
         WHEN inbound_status<>'confirmed' THEN inbound_status
         WHEN visit_order_uncertain OR next_order_uncertain
              OR (next_visit_number IS NOT NULL AND next_code IS NULL)
              OR departed_at>next_arrived_at THEN 'unknown_outcome_order'
         WHEN next_visit_number IS NOT NULL AND
              (departed_at IS NULL OR disposition IS DISTINCT FROM 'transferred')
              THEN 'unknown_outbound_transfer_evidence'
         WHEN next_visit_number IS NOT NULL AND next_code=origin_code THEN 'direct_return'
         WHEN next_visit_number IS NOT NULL THEN 'next_transfer_to_other_code'
         WHEN departed_at=stay_end AND disposition=stay_disposition
              AND simple_stay_disposition IN ('released','deported') THEN 'verified_release_or_deportation'
         WHEN stay_end IS NULL THEN 'unknown_open_stay'
         ELSE 'unknown_terminal_disposition'
       END AS outcome_reason
    FROM paths
)
SELECT person_id, stay_id, stay_start, visit_number, arrived_at,
       arrival_stint_id, arrival_source_file, arrival_source_sheet, arrival_source_row,
       origin_code, code AS destination_code, origin_departed_at, origin_disposition,
       departed_at, disposition AS destination_disposition, next_arrived_at, next_code,
       stay_end, stay_disposition, simple_stay_disposition, visit_stint_rows,
       inbound_status, outcome_reason,
       CASE WHEN outcome_reason='direct_return' THEN true
            WHEN outcome_reason IN ('next_transfer_to_other_code','verified_release_or_deportation') THEN false
       END AS direct_return
FROM classified;

CREATE TEMP TABLE label_counts AS
SELECT inbound_status, outcome_reason,
       CASE WHEN direct_return THEN 'true' WHEN direct_return=false THEN 'false' ELSE 'unknown' END AS label_state,
       count(*) AS candidate_arrivals
FROM assessed GROUP BY ALL ORDER BY inbound_status, outcome_reason;

-- Validate nullable outcomes and uniqueness before writing anything.
SELECT CASE WHEN count(*)=count(DISTINCT(stay_id,visit_number)) THEN true ELSE error('Duplicate candidate key') END AS checked
FROM assessed;
SELECT CASE WHEN count(*)=0 THEN true ELSE error('Inconsistent label or sequence') END AS checked
FROM assessed
WHERE (inbound_status<>'confirmed' AND direct_return IS NOT NULL)
   OR (direct_return IS TRUE AND (next_code IS DISTINCT FROM origin_code OR origin_code=destination_code OR next_arrived_at<=arrived_at))
   OR (outcome_reason='next_transfer_to_other_code' AND (next_code=origin_code OR next_code=destination_code OR next_arrived_at<=arrived_at))
   OR (starts_with(outcome_reason,'unknown_') IS DISTINCT FROM (direct_return IS NULL))
   OR (outcome_reason='verified_release_or_deportation' AND (next_arrived_at IS NOT NULL OR departed_at IS DISTINCT FROM stay_end));
   
COPY (SELECT * FROM assessed ORDER BY stay_id, visit_number)
TO (coalesce(getvariable('label_output_dir')::VARCHAR, '.') || '/ice_direct_return_labels.parquet') (FORMAT PARQUET, COMPRESSION ZSTD);
COPY label_counts TO (coalesce(getvariable('label_output_dir')::VARCHAR, '.') || '/ice_direct_return_counts.csv') (HEADER, DELIMITER ',');
SELECT * FROM label_counts;
SELECT count(*) AS candidates, count_if(inbound_status='confirmed') AS confirmed_inbound,
       count(direct_return) AS resolved, count_if(direct_return) AS returns,
       count_if(direct_return=false) AS nonreturns, count_if(direct_return IS NULL) AS unresolved
FROM assessed;
)---"
FEATURE_SQL <- r"---(-- Run using DuckDB from the bundle working directory. Set variables to override paths.
SET threads=6;
SET memory_limit='7GB';

CREATE TEMP TABLE events AS
SELECT person_id, stay_id, visit_number, stay_start, arrived_at, origin_departed_at,
       origin_code, destination_code, origin_code||'>'||destination_code AS route,
       direct_return,
       CASE WHEN outcome_reason IN ('direct_return','next_transfer_to_other_code') THEN next_arrived_at
            WHEN outcome_reason='verified_release_or_deportation' THEN departed_at END AS resolved_at
FROM read_parquet(coalesce(getvariable('label_path')::VARCHAR,'ice_direct_return_labels.parquet'))
WHERE inbound_status='confirmed' AND arrived_at<TIMESTAMP '2026-07-01';

CREATE TEMP TABLE operational AS
SELECT *,
       date_diff('minute',stay_start,arrived_at)/1440.0 AS custody_days,
       date_diff('minute',origin_departed_at,arrived_at)/60.0 AS inbound_hours,
       date_diff('minute',lag(arrived_at) OVER stay_seq,arrived_at)/1440.0 AS days_since_last_arrival,
       date_diff('minute',lag(arrived_at) OVER (PARTITION BY stay_id,destination_code ORDER BY visit_number),arrived_at)/1440.0 AS days_since_last_destination,
       count(*) OVER stay_previous AS prior_confirmed_arrivals_in_stay,
       count(*) OVER (PARTITION BY stay_id,destination_code ORDER BY visit_number ROWS BETWEEN UNBOUNDED PRECEDING AND 1 PRECEDING) AS previous_confirmed_destinations,
       count(*) OVER (PARTITION BY stay_id,route ORDER BY visit_number ROWS BETWEEN UNBOUNDED PRECEDING AND 1 PRECEDING) AS previous_confirmed_same_route,
       count(*) OVER (PARTITION BY person_id ORDER BY arrived_at RANGE BETWEEN UNBOUNDED PRECEDING AND INTERVAL '1 second' PRECEDING) AS previous_person_arrivals,
       count(*) OVER (PARTITION BY route ORDER BY arrived_at RANGE BETWEEN INTERVAL '30 days' PRECEDING AND INTERVAL '1 second' PRECEDING) AS route_arrivals_30d,
       count(*) OVER (PARTITION BY destination_code ORDER BY arrived_at RANGE BETWEEN INTERVAL '30 days' PRECEDING AND INTERVAL '1 second' PRECEDING) AS destination_arrivals_30d,
       hour(arrived_at) AS arrival_hour,
       dayofweek(arrived_at) AS arrival_weekday,
       month(arrived_at) AS arrival_month,
       date_diff('day',DATE '2022-10-01',arrived_at::DATE) AS calendar_day
FROM events
WINDOW stay_seq AS (PARTITION BY stay_id ORDER BY visit_number),
       stay_previous AS (stay_seq ROWS BETWEEN UNBOUNDED PRECEDING AND 1 PRECEDING);

CREATE TEMP TABLE daily_outcomes AS
SELECT resolved_at::DATE AS known_day,route,origin_code,destination_code,count(*) AS n,count_if(direct_return) AS k
FROM events WHERE direct_return IS NOT NULL AND resolved_at IS NOT NULL AND resolved_at<TIMESTAMP '2026-01-01'
GROUP BY ALL;

CREATE TEMP TABLE accumulated AS
WITH grouped AS (
    SELECT CASE WHEN grouping(route)=0 THEN 'route' WHEN grouping(origin_code)=0 THEN 'origin'
                WHEN grouping(destination_code)=0 THEN 'destination' ELSE 'overall' END AS level,
           coalesce(route,origin_code,destination_code,'all') AS key,known_day,sum(n) AS n,sum(k) AS k
    FROM daily_outcomes GROUP BY GROUPING SETS ((route,known_day),(origin_code,known_day),(destination_code,known_day),(known_day))
)
SELECT level,key,known_day,sum(n) OVER w AS n,sum(k) OVER w AS k
FROM grouped WINDOW w AS (PARTITION BY level,key ORDER BY known_day ROWS UNBOUNDED PRECEDING);

CREATE TEMP TABLE periods(stage VARCHAR,freeze_day DATE,end_day DATE);
INSERT INTO periods VALUES ('tune',DATE '2025-07-01',DATE '2025-10-01'),
                           ('select',DATE '2025-10-01',DATE '2026-01-01'),
                           ('final',DATE '2026-01-01',DATE '2026-07-01');

CREATE TEMP TABLE inputs AS
SELECT p.stage,
       CASE WHEN o.arrived_at<p.freeze_day THEN 'train'
            WHEN p.stage<>'final' THEN 'validation'
            WHEN o.arrived_at<DATE '2026-04-01' THEN 'jan_mar'
            ELSE 'apr_jun' END AS partition,
       least(arrived_at::DATE,freeze_day) AS feature_day,
       o.*
FROM operational o JOIN periods p ON o.arrived_at<p.end_day
WHERE (o.arrived_at<p.freeze_day AND o.resolved_at<p.freeze_day)
   OR (o.arrived_at>=p.freeze_day AND (p.stage='final' OR o.resolved_at<p.end_day));

CREATE TEMP TABLE feature_rows AS
WITH global_history AS (SELECT * FROM accumulated WHERE level='overall'),
     route_history AS (SELECT * FROM accumulated WHERE level='route'),
     origin_history AS (SELECT * FROM accumulated WHERE level='origin'),
     dest_history AS (SELECT * FROM accumulated WHERE level='destination'),
     merged AS (
         SELECT i.*, coalesce(g.k/nullif(g.n,0),0.062) AS asof_rate,
                coalesce(r.n,0) AS route_labels,coalesce(r.k,0) AS route_returns,
                coalesce(s.n,0) AS origin_labels,coalesce(s.k,0) AS origin_returns,
                coalesce(d.n,0) AS destination_labels,coalesce(d.k,0) AS destination_returns,
                coalesce(r.n,0)-coalesce(old.n,0) AS route_labels_90d,
                coalesce(r.k,0)-coalesce(old.k,0) AS route_returns_90d,
                greatest(g.known_day,r.known_day,s.known_day,d.known_day,old.known_day) AS latest_history_day
         FROM inputs i
         ASOF LEFT JOIN global_history g ON i.feature_day>g.known_day
         ASOF LEFT JOIN route_history r ON i.route=r.key AND i.feature_day>r.known_day
         ASOF LEFT JOIN origin_history s ON i.origin_code=s.key AND i.feature_day>s.known_day
         ASOF LEFT JOIN dest_history d ON i.destination_code=d.key AND i.feature_day>d.known_day
         ASOF LEFT JOIN route_history old ON i.route=old.key AND i.feature_day-90>old.known_day
     )
SELECT *,
       (route_returns+5*asof_rate)/(route_labels+5) AS route_rate,
       (origin_returns+20*asof_rate)/(origin_labels+20) AS origin_rate,
       (destination_returns+20*asof_rate)/(destination_labels+20) AS destination_rate,
       (route_returns_90d+10*asof_rate)/(route_labels_90d+10) AS recent_route_rate
FROM merged;

SELECT CASE WHEN count(*)=0 THEN true ELSE error('An outcome feature uses non-prior history') END AS checked
FROM feature_rows WHERE latest_history_day>=feature_day OR route_labels_90d<0 OR route_returns_90d<0;

COPY (SELECT * FROM feature_rows WHERE stage='tune' ORDER BY partition,arrived_at,stay_id,visit_number)
TO (coalesce(getvariable('model_output_dir')::VARCHAR,'.') || '/tune.parquet') (FORMAT PARQUET, COMPRESSION ZSTD);
COPY (SELECT * FROM feature_rows WHERE stage='select' ORDER BY partition,arrived_at,stay_id,visit_number)
TO (coalesce(getvariable('model_output_dir')::VARCHAR,'.') || '/select.parquet') (FORMAT PARQUET, COMPRESSION ZSTD);
COPY (SELECT * FROM feature_rows WHERE stage='final' ORDER BY partition,arrived_at,stay_id,visit_number)
TO (coalesce(getvariable('model_output_dir')::VARCHAR,'.') || '/final.parquet') (FORMAT PARQUET, COMPRESSION ZSTD);
SELECT stage,partition,count(*) AS arrivals,count(direct_return) AS resolved,count_if(direct_return) AS positives,
       min(arrived_at),max(arrived_at),max(latest_history_day)
FROM feature_rows GROUP BY 1,2 ORDER BY 1,2;
)---"

ice_assert <- function(condition, message) {
  if (!isTRUE(condition)) stop(message, call. = FALSE)
  invisible(TRUE)
}

require_packages <- function(packages, ...) {
  packages <- unique(c(packages, ...))
  missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) {
    command <- paste0("install.packages(c(", paste(encodeString(missing, quote = '"'), collapse = ", "), "))")
    stop("Missing native R packages: ", paste(missing, collapse = ", "),
         ". Run in R: ", command, call. = FALSE)
  }
  invisible(TRUE)
}

clip_prob <- function(p) pmin(pmax(as.numeric(p), EPS), 1 - EPS)

file_sha256 <- function(path) {
  require_packages("digest")
  ice_assert(file.exists(path) && !dir.exists(path), paste("File does not exist:", path))
  digest::digest(file = path, algo = "sha256")
}

script_directory <- function() {
  argument <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  if (length(argument)) return(dirname(normalizePath(sub("^--file=", "", argument[1]), winslash = "/", mustWork = TRUE)))
  for (frame in rev(sys.frames())) {
    if (!is.null(frame$ofile)) return(dirname(normalizePath(frame$ofile, winslash = "/", mustWork = TRUE)))
  }
  normalizePath(getwd(), winslash = "/", mustWork = TRUE)
}

parse_cli_args <- function(args = commandArgs(trailingOnly = TRUE), defaults = list(), flags = character()) {
  result <- defaults
  i <- 1L
  while (i <= length(args)) {
    token <- args[i]
    ice_assert(startsWith(token, "--"), paste("Expected an option, found:", token))
    token <- substring(token, 3L)
    equal <- regexpr("=", token, fixed = TRUE)[1]
    has_value <- equal > 0L
    key <- if (has_value) substring(token, 1L, equal - 1L) else token
    key <- gsub("-", "_", key, fixed = TRUE)
    ice_assert(key %in% names(defaults), paste("Unknown option:", key))
    if (key %in% flags) {
      ice_assert(!has_value, paste("Flag takes no value:", key))
      result[[key]] <- TRUE
    } else {
      if (has_value) {
        value <- substring(token, equal + 1L)
      } else {
        i <- i + 1L
        ice_assert(i <= length(args) && !startsWith(args[i], "--"), paste("Missing value for:", key))
        value <- args[i]
      }
      result[[key]] <- value
    }
    i <- i + 1L
  }
  result
}

ice_connect <- function(threads = THREADS, memory_limit = "7GB") {
  require_packages(c("DBI", "duckdb"))
  ice_assert(length(threads) == 1L && is.finite(threads) && threads >= 1 && threads == floor(threads),
             "threads must be a positive integer")
  connection <- DBI::dbConnect(duckdb::duckdb(), dbdir = ":memory:", bigint = "numeric")
  ok <- FALSE
  on.exit(if (!ok) DBI::dbDisconnect(connection, shutdown = TRUE), add = TRUE)
  DBI::dbExecute(connection, paste0("SET threads = ", as.integer(threads)))
  DBI::dbExecute(connection, paste0("SET memory_limit = ", DBI::dbQuoteString(connection, memory_limit)))
  DBI::dbExecute(connection, "SET TimeZone = 'UTC'")
  DBI::dbExecute(connection, "SET preserve_insertion_order = true")
  ok <- TRUE
  connection
}

ice_normalise_frame <- function(frame) {
  for (name in names(frame)) {
    if (inherits(frame[[name]], "integer64")) frame[[name]] <- as.numeric(frame[[name]])
    if (inherits(frame[[name]], "POSIXt")) {
      frame[[name]] <- as.POSIXct(as.numeric(frame[[name]]), origin = "1970-01-01", tz = "UTC")
    }
  }
  for (name in intersect(c("person_id", "stay_id", CODES), names(frame))) frame[[name]] <- as.character(frame[[name]])
  frame
}

read_parquet <- function(path, threads = THREADS, memory_limit = "7GB") {
  ice_assert(file.exists(path) && !dir.exists(path), paste("Parquet file does not exist:", path))
  connection <- ice_connect(threads, memory_limit)
  on.exit(DBI::dbDisconnect(connection, shutdown = TRUE), add = TRUE)
  # Only SELECT reads the supplied file. No persistent database is opened.
  query <- paste0("SELECT * FROM read_parquet(", DBI::dbQuoteString(connection, normalizePath(path, winslash = "/")), ")")
  ice_normalise_frame(DBI::dbGetQuery(connection, query))
}

write_parquet <- function(data, path, overwrite = FALSE) {
  ice_assert(is.data.frame(data), "write_parquet requires a data.frame")
  ice_assert(!file.exists(path) || overwrite, paste("Output exists:", path))
  ice_assert(!dir.exists(path), paste("Output path is a directory:", path))
  ice_assert(dir.exists(dirname(path)), paste("Output directory does not exist:", dirname(path)))
  connection <- ice_connect()
  on.exit(DBI::dbDisconnect(connection, shutdown = TRUE), add = TRUE)
  duckdb::duckdb_register(connection, "ice_write_frame", data)
  query <- paste0("COPY ice_write_frame TO ", DBI::dbQuoteString(connection, ice_absolute_path(path)),
                  " (FORMAT PARQUET, COMPRESSION ZSTD)")
  DBI::dbExecute(connection, query)
  invisible(path)
}

ice_utc <- function(value, name) {
  if (inherits(value, "POSIXt")) {
    result <- as.POSIXct(as.numeric(value), origin = "1970-01-01", tz = "UTC")
  } else if (inherits(value, "Date")) {
    result <- as.POSIXct(value, tz = "UTC")
  } else if (is.character(value)) {
    result <- as.POSIXct(value, tz = "UTC", tryFormats = c("%Y-%m-%d %H:%M:%OS", "%Y-%m-%d"))
  } else {
    stop("Unsupported timestamp type: ", name, call. = FALSE)
  }
  ice_assert(identical(is.na(result), is.na(value)), paste("Invalid timestamp column:", name))
  result
}

load_stage <- function(folder, stage) {
  ice_assert(stage %in% names(HISTORICAL_STAGES), "stage must be tune, select, or final")
  path <- file.path(folder, paste0(stage, ".parquet"))
  frame <- read_parquet(path)
  ice_assert(!anyDuplicated(names(frame)), "Duplicate feature columns")
  missing <- setdiff(c(FEATURES, CODES, AUDIT_COLS), names(frame))
  ice_assert(!length(missing), paste("Missing feature/audit columns:", paste(missing, collapse = ", ")))
  ice_assert(nrow(frame) > 0L, paste("No arrivals in", path))
  ice_assert(all(!is.na(frame$stage) & frame$stage == stage), "Stage values disagree with the requested file")
  partitions <- if (stage == "final") c("train", "jan_mar", "apr_jun") else c("train", "validation")
  ice_assert(all(!is.na(frame$partition) & frame$partition %in% partitions), "Invalid partition values")
  for (name in c("person_id", "stay_id", CODES)) {
    ice_assert(all(!is.na(frame[[name]]) & nzchar(trimws(frame[[name]]))), paste("Missing/blank", name))
  }
  visit <- suppressWarnings(as.numeric(frame$visit_number))
  ice_assert(all(is.finite(visit) & visit >= 2 & visit == floor(visit)), "visit_number must be an integer at least two")
  ice_assert(!anyDuplicated(frame[c("stay_id", "visit_number")]), "Repeated (stay_id, visit_number) key")
  ice_assert(all(frame$origin_code != frame$destination_code), "A transfer must change recorded code")
  ice_assert(all(frame$route == paste(frame$origin_code, frame$destination_code, sep = ">")), "Route/code disagreement")
  known <- !is.na(frame$direct_return)
  ice_assert(is.logical(frame$direct_return) || is.numeric(frame$direct_return), "Labels must be logical or numeric 0/1")
  ice_assert(all(frame$direct_return[known] %in% c(FALSE, TRUE)), "Labels must be Boolean/0/1 or NA")
  for (name in c("stay_start", "arrived_at", "origin_departed_at", "resolved_at", "feature_day", "latest_history_day")) {
    frame[[name]] <- ice_utc(frame[[name]], name)
  }
  for (name in c("stay_start", "arrived_at", "origin_departed_at", "feature_day")) {
    ice_assert(!anyNA(frame[[name]]), paste("Missing required timestamp:", name))
  }
  ice_assert(all(frame$arrived_at >= frame$stay_start), "Arrival precedes custody stay")
  ice_assert(all(frame$origin_departed_at <= frame$arrived_at), "Inbound departure follows arrival")
  ice_assert(all(known == !is.na(frame$resolved_at)), "Label availability disagrees with resolved_at")
  ice_assert(all(frame$resolved_at[known] >= frame$arrived_at[known]), "Outcome precedes arrival")
  freeze <- as.POSIXct(HISTORICAL_STAGES[[stage]][["freeze"]], tz = "UTC")
  end <- as.POSIXct(HISTORICAL_STAGES[[stage]][["end"]], tz = "UTC")
  is_train <- frame$partition == "train"
  ice_assert(any(is_train) && any(!is_train), paste(stage, "needs training and evaluation arrivals"))
  ice_assert(all(known[is_train]), "Training outcomes must be resolved")
  ice_assert(all(frame$arrived_at[is_train] < freeze & frame$resolved_at[is_train] < freeze),
             "Training uses events unavailable before its cutoff")
  ice_assert(all(frame$arrived_at[!is_train] >= freeze & frame$arrived_at[!is_train] < end),
             "Evaluation arrival is outside its historical window")
  if (stage != "final") {
    ice_assert(all(known[!is_train]) && all(frame$resolved_at[!is_train] < end),
               "Development evaluation outcome was unavailable before fold end")
  } else {
    april <- as.POSIXct("2026-04-01", tz = "UTC")
    ice_assert(all(frame$arrived_at[frame$partition == "jan_mar"] < april), "jan_mar contains an April-or-later arrival")
    ice_assert(all(frame$arrived_at[frame$partition == "apr_jun"] >= april), "apr_jun contains a pre-April arrival")
  }
  arrival_day <- as.POSIXct(as.Date(frame$arrived_at, tz = "UTC"), tz = "UTC")
  expected_day <- pmin(as.numeric(arrival_day), as.numeric(freeze))
  ice_assert(all(as.numeric(frame$feature_day) == expected_day), "feature_day is not min(arrival date, freeze date)")
  history <- !is.na(frame$latest_history_day)
  ice_assert(all(frame$latest_history_day[history] < frame$feature_day[history]), "Outcome history is not strictly prior")
  for (name in RATE_COLS) {
    value <- suppressWarnings(as.numeric(frame[[name]]))
    ice_assert(all(is.finite(value) & value >= 0 & value <= 1), paste("Invalid rate feature:", name))
  }
  for (name in c(TIME_COLS, COUNT_COLS)) {
    value <- suppressWarnings(as.numeric(frame[[name]]))
    ice_assert(identical(is.na(value), is.na(frame[[name]])) && all(is.finite(value[!is.na(value)])),
               paste("Invalid numeric feature:", name))
    if (name %in% COUNT_COLS) ice_assert(all(value[!is.na(value)] >= 0), paste("Negative count/duration:", name))
  }
  for (prefix in c("route", "origin", "destination", "route_90d")) {
    n_name <- if (prefix == "route_90d") "route_labels_90d" else paste0(prefix, "_labels")
    k_name <- if (prefix == "route_90d") "route_returns_90d" else paste0(prefix, "_returns")
    n <- suppressWarnings(as.numeric(frame[[n_name]]))
    k <- suppressWarnings(as.numeric(frame[[k_name]]))
    ice_assert(all(is.finite(n) & is.finite(k) & n >= 0 & k >= 0 & k <= n), paste("Invalid history counts:", prefix))
  }
  ice_assert(all(frame$route_labels_90d <= frame$route_labels), "90-day support exceeds total route support")
  train <- frame[is_train, , drop = FALSE]
  test <- frame[!is_train, , drop = FALSE]
  rownames(train) <- NULL
  rownames(test) <- NULL
  # Subsetting preserves the original stored order; never reorder or fill NA labels.
  list(train = train, test = test)
}

ice_strip_cli_mode <- function(sql) {
  lines <- strsplit(sql, "\n", fixed = TRUE)[[1]]
  lines <- lines[!grepl("^\\s*\\.mode\\s+\\S+\\s*$", lines, perl = TRUE)]
  ice_assert(!any(grepl("^\\s*\\.", lines, perl = TRUE)), "Unexpected DuckDB CLI directive")
  paste(lines, collapse = "\n")
}

ice_label_sql <- function() {
  sql <- LABEL_SQL
  replacements <- c(
    "'data/processed/detention-stints-latest-*.csv'" = "getvariable('stint_files')",
    "'data/processed/detention-stays-latest_*.csv'" = "getvariable('stay_files')"
  )
  for (literal in names(replacements)) {
    match <- gregexpr(literal, sql, fixed = TRUE)[[1]]
    ice_assert(length(match) == 1L && match[1] > 0, "Recovered SQL input path changed unexpectedly")
    sql <- sub(literal, replacements[[literal]], sql, fixed = TRUE)
  }
  sql
}

ice_run_sql <- function(connection, sql, threads, memory_limit) {
  sql <- ice_strip_cli_mode(sql)
  sql <- sub("SET threads=6;", paste0("SET threads=", as.integer(threads), ";"), sql, fixed = TRUE)
  sql <- sub("SET memory_limit='7GB';", paste0("SET memory_limit=", DBI::dbQuoteString(connection, memory_limit), ";"), sql, fixed = TRUE)
  # The native driver parses and executes all statements in order; only the final
  # SELECT is returned. Every original SQL integrity check is still executed.
  # https://cran.r-project.org/web/packages/duckdb/refman/duckdb.html (Multiple statements)
  DBI::dbGetQuery(connection, sql)
}

ice_absolute_path <- function(path) {
  ice_assert(length(path) == 1L && !is.na(path) && nzchar(path), "A nonempty path is required")
  path <- path.expand(path)
  if (file.exists(path) || dir.exists(path)) return(normalizePath(path, winslash = "/", mustWork = TRUE))
  parent <- dirname(path)
  ice_assert(parent != path, paste("Cannot resolve path:", path))
  if (basename(path) == ".") return(ice_absolute_path(parent))
  if (basename(path) == "..") return(dirname(ice_absolute_path(parent)))
  file.path(ice_absolute_path(parent), basename(path))
}

ice_path_compare <- function(path) {
  path <- gsub("\\\\", "/", path)
  if (.Platform$OS.type == "windows") tolower(path) else path
}

ice_paths_overlap <- function(left, right) {
  left <- sub("/+$", "", ice_path_compare(left))
  right <- sub("/+$", "", ice_path_compare(right))
  left == right || startsWith(left, paste0(right, "/")) || startsWith(right, paste0(left, "/"))
}

ice_is_symlink <- function(path) {
  target <- Sys.readlink(path)
  length(target) == 1L && !is.na(target) && nzchar(target)
}

ice_data_paths <- function(options) {
  output <- ice_absolute_path(options$output_dir)
  ice_assert(!file.exists(output) || dir.exists(output), "--output-dir is not a directory")
  labels <- if (!is.null(options$labels)) ice_absolute_path(options$labels) else NULL
  inputs <- list()
  if (!is.null(labels)) {
    ice_assert(file.exists(labels) && !dir.exists(labels), paste("Label input does not exist:", labels))
  } else {
    ice_assert(!is.null(options$data_dir), "--data-dir is required unless --labels is supplied")
    raw <- ice_absolute_path(options$data_dir)
    ice_assert(dir.exists(raw), paste("Raw input directory does not exist:", raw))
    ice_assert(!ice_paths_overlap(output, raw), "Raw input and output directories must not overlap; use separate sibling directories")
    inputs <- list(
      stint_files = sort(list.files(raw, pattern = "^detention-stints-latest-.*\\.csv$", full.names = TRUE)),
      stay_files = sort(list.files(raw, pattern = "^detention-stays-latest_.*\\.csv$", full.names = TRUE))
    )
    for (kind in names(inputs)) {
      ice_assert(length(inputs[[kind]]) > 0L && all(file.exists(inputs[[kind]]) & !dir.exists(inputs[[kind]])),
                 paste("No valid", kind, "matched under", raw))
      inputs[[kind]] <- normalizePath(inputs[[kind]], winslash = "/", mustWork = TRUE)
      ice_assert(!any(vapply(inputs[[kind]], function(path) ice_paths_overlap(output, path), logical(1))),
                 "A raw input resolves inside the output directory")
    }
  }
  filenames <- c("tune.parquet", "select.parquet", "final.parquet", "data_loading_summary.rds")
  if (is.null(labels)) filenames <- c(filenames, "ice_direct_return_labels.parquet", "ice_direct_return_counts.csv")
  for (name in filenames) {
    target <- file.path(output, name)
    ice_assert(!ice_is_symlink(target), paste("Refusing an output symlink:", target))
    if (!is.null(labels)) ice_assert(ice_path_compare(ice_absolute_path(target)) != ice_path_compare(labels),
                                    paste("Generated output would overwrite --labels input:", target))
    ice_assert(!dir.exists(target), paste("Output target is a directory:", target))
    ice_assert(isTRUE(options$overwrite) || !file.exists(target), paste("Output exists; use --overwrite:", target))
  }
  list(output = output, labels = labels, inputs = inputs, filenames = filenames)
}

ice_count_differences <- function(label_counts, stage_counts) {
  differences <- character()
  for (metric in names(ORIGINAL_LABEL_COUNTS)) {
    actual <- label_counts[[metric]][1]
    expected <- ORIGINAL_LABEL_COUNTS[[metric]]
    if (actual != expected) differences <- c(differences, sprintf("labels/%s: %.0f (original %.0f)", metric, actual, expected))
  }
  for (partition in names(ORIGINAL_FINAL_COUNTS)) {
    row <- stage_counts[stage_counts$stage == "final" & stage_counts$partition == partition, , drop = FALSE]
    for (metric in names(ORIGINAL_FINAL_COUNTS[[partition]])) {
      actual <- if (nrow(row)) row[[metric]][1] else 0
      expected <- ORIGINAL_FINAL_COUNTS[[partition]][[metric]]
      if (actual != expected) differences <- c(differences, sprintf("final/%s/%s: %.0f (original %.0f)", partition, metric, actual, expected))
    }
  }
  differences
}

build_data <- function(options) {
  require_packages(c("DBI", "duckdb", "digest"))
  options$threads <- suppressWarnings(as.numeric(options$threads))
  ice_assert(length(options$threads) == 1L && is.finite(options$threads) && options$threads >= 1 && options$threads == floor(options$threads),
             "--threads must be a positive integer")
  paths <- ice_data_paths(options)
  if (!dir.exists(paths$output)) dir.create(paths$output, recursive = TRUE)
  staging <- tempfile(pattern = ".ice-load-", tmpdir = paths$output)
  ice_assert(dir.create(staging), "Could not create a staging directory under output")
  on.exit(unlink(staging, recursive = TRUE, force = TRUE), add = TRUE)
  connection <- ice_connect(options$threads, options$memory_limit)
  on.exit(if (!is.null(connection) && DBI::dbIsValid(connection)) DBI::dbDisconnect(connection, shutdown = TRUE), add = TRUE)
  DBI::dbExecute(connection, paste0("SET temp_directory = ", DBI::dbQuoteString(connection, file.path(staging, "duckdb_spill"))))
  labels <- paths$labels
  if (is.null(labels)) {
    for (kind in names(paths$inputs)) {
      values <- paste(as.character(DBI::dbQuoteString(connection, paths$inputs[[kind]])), collapse = ", ")
      DBI::dbExecute(connection, paste0("SET VARIABLE ", kind, " = [", values, "]"))
    }
    DBI::dbExecute(connection, paste0("SET VARIABLE label_output_dir = ", DBI::dbQuoteString(connection, staging)))
    invisible(ice_run_sql(connection, ice_label_sql(), options$threads, options$memory_limit))
    labels <- file.path(staging, "ice_direct_return_labels.parquet")
  }
  label_counts <- DBI::dbGetQuery(connection, paste0(
    "SELECT count(*) AS arrivals, count(direct_return) AS resolved, count_if(direct_return) AS positives FROM read_parquet(",
    DBI::dbQuoteString(connection, labels), ")"))
  DBI::dbExecute(connection, paste0("SET VARIABLE label_path = ", DBI::dbQuoteString(connection, labels)))
  DBI::dbExecute(connection, paste0("SET VARIABLE model_output_dir = ", DBI::dbQuoteString(connection, staging)))
  invisible(ice_run_sql(connection, FEATURE_SQL, options$threads, options$memory_limit))
  stage_counts <- DBI::dbGetQuery(connection,
    "SELECT stage, partition, count(*) AS arrivals, count(direct_return) AS resolved, count_if(direct_return) AS positives FROM feature_rows GROUP BY 1,2 ORDER BY 1,2")
  DBI::dbDisconnect(connection, shutdown = TRUE)
  connection <- NULL
  for (stage in names(HISTORICAL_STAGES)) {
    data <- load_stage(staging, stage)
    rm(data)
    invisible(gc())
  }
  differences <- ice_count_differences(label_counts, stage_counts)
  if (length(differences)) {
    detail <- paste(differences, collapse = "; ")
    ice_assert(!isTRUE(options$strict_original), paste("--strict-original count check failed:", detail))
    warning("Counts differ from the archived extract: ", detail,
            ". Historical dates are unchanged; original performance scores do not carry forward.", call. = FALSE)
  }
  feature_hashes <- setNames(vapply(names(HISTORICAL_STAGES), function(stage) file_sha256(file.path(staging, paste0(stage, ".parquet"))), character(1)),
                            names(HISTORICAL_STAGES))
  manifest <- list(
    protocol = "historical recorded-code direct return; no fixed outcome horizon",
    source_archives = c("ICE_Direct_Return_Labels.zip", "ICE_Model_Tournament.zip"),
    implementation = "Native R, DBI, DuckDB; original SQL embedded",
    historical_stages = HISTORICAL_STAGES, early_history_fallback = 0.062,
    pooling_strengths = c(route = 5, origin = 20, destination = 20, recent_route = 10),
    seed = SEED, threads = options$threads, memory_limit = options$memory_limit,
    R_version = R.version.string,
    package_versions = vapply(c("DBI", "duckdb", "digest"), function(package) as.character(utils::packageVersion(package)), character(1)),
    source_labels = paths$labels, source_csvs = paths$inputs,
    label_counts = label_counts, stage_counts = stage_counts, feature_sha256 = feature_hashes,
    original_count_differences = differences, strict_original = isTRUE(options$strict_original),
    validation_status = "Structural and historical split checks passed. New untouched model validation remains pending."
  )
  saveRDS(manifest, file.path(staging, "data_loading_summary.rds"), version = 3)
  # Validation errors leave existing outputs intact. Publish only after checks pass.
  for (name in paths$filenames) {
    target <- file.path(paths$output, name)
    ice_assert(isTRUE(options$overwrite) || !file.exists(target), paste("Output appeared during the run:", target))
    if (file.exists(target)) ice_assert(unlink(target) == 0L, paste("Could not replace:", target))
    ice_assert(file.rename(file.path(staging, name), target), paste("Could not publish:", target))
  }
  message("Generated files in ", paths$output)
  print(label_counts, row.names = FALSE)
  print(stage_counts, row.names = FALSE)
  invisible(manifest)
}

loader_main <- function(args = commandArgs(trailingOnly = TRUE)) {
  defaults <- list(data_dir = NULL, labels = NULL, output_dir = NULL, threads = THREADS,
                   memory_limit = "7GB", overwrite = FALSE, strict_original = FALSE, help = FALSE)
  options <- parse_cli_args(args, defaults, flags = c("overwrite", "strict_original", "help"))
  if (isTRUE(options$help)) {
    cat("Rscript load_data.R --data-dir DIR --output-dir DIR [--threads 6] [--memory-limit 7GB]\n",
        "Rscript load_data.R --labels FILE.parquet --output-dir DIR\n",
        "Optional flags: --overwrite, --strict-original. Stage files: tune/select/final.parquet.\n",
        "Install: install.packages(c(\"DBI\", \"duckdb\", \"digest\"))\n", sep = "")
    return(invisible(NULL))
  }
  ice_assert(!is.null(options$output_dir), "--output-dir is required")
  build_data(options)
}

if (sys.nframe() == 0L) {
  tryCatch(loader_main(), error = function(error) {
    message("load_data.R: ", conditionMessage(error))
    quit(save = "no", status = 2L)
  })
}
