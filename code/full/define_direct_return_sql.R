# Original labels and aggregate history queries from circular_transfers_processing.Rmd.
# High-cardinality timestamp counts are computed in R immediately after this query.
# constants from load_data.R
SEED <- 812L
THREADS <- 6L
MEMORY_LIMIT <- "5GB"
EARLY_FALLBACK <- 0.062                      # his early-history fallback rate
POOLING <- c(origin = 20, destination = 20)  # his pooling strengths (route 5 and recent route 10 are not used at book-in)
RATE_COLS <- c("asof_rate", "origin_rate", "destination_rate")
TIME_COLS <- c("book_in_hour", "book_in_weekday", "calendar_day")
COUNT_COLS <- c("origin_labels", "destination_labels", "destination_arrivals_30d", "previous_person_arrivals")
HISTORY_FEATURES <- c(RATE_COLS, TIME_COLS, COUNT_COLS)
ORIGINAL_LABEL_COUNTS <- c(arrivals = 1823112, resolved = 1736306, positives = 108103)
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
