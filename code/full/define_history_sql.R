# His build_features.sql, adapted to one row per stay. The events, daily_outcomes and
# accumulated tables are his, unchanged except for the two fixed date caps of his
# tune/select/final stages (not used here). His per-arrival operational, periods,
# inputs and feature_rows tables are replaced by stay_inputs / stay_feature_rows.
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
WHERE inbound_status='confirmed';

CREATE TEMP TABLE daily_outcomes AS
SELECT resolved_at::DATE AS known_day,route,origin_code,destination_code,count(*) AS n,count_if(direct_return) AS k
FROM events WHERE direct_return IS NOT NULL AND resolved_at IS NOT NULL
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

-- one row per stay: its first facility code and book-in day
CREATE TEMP TABLE stay_inputs AS
SELECT stay_id, person_id, stay_start, first_code, stay_start::DATE AS feature_day
FROM stay_first_codes;

CREATE TEMP TABLE stay_feature_rows AS
WITH global_history AS (SELECT * FROM accumulated WHERE level='overall'),
     origin_history AS (SELECT * FROM accumulated WHERE level='origin'),
     dest_history AS (SELECT * FROM accumulated WHERE level='destination'),
     merged AS (
         SELECT i.*, coalesce(g.k/nullif(g.n,0),0.062) AS asof_rate,
                coalesce(s.n,0) AS origin_labels,coalesce(s.k,0) AS origin_returns,
                coalesce(d.n,0) AS destination_labels,coalesce(d.k,0) AS destination_returns,
                greatest(g.known_day,s.known_day,d.known_day) AS latest_history_day
         FROM stay_inputs i
         ASOF LEFT JOIN global_history g ON i.feature_day>g.known_day
         ASOF LEFT JOIN origin_history s ON i.first_code=s.key AND i.feature_day>s.known_day
         ASOF LEFT JOIN dest_history d ON i.first_code=d.key AND i.feature_day>d.known_day
     )
SELECT *,
       (origin_returns+20*asof_rate)/(origin_labels+20) AS origin_rate,
       (destination_returns+20*asof_rate)/(destination_labels+20) AS destination_rate,
       0 AS destination_arrivals_30d, 0 AS previous_person_arrivals,



       hour(stay_start) AS book_in_hour,
       dayofweek(stay_start) AS book_in_weekday,
       date_diff('day',DATE '2022-10-01',stay_start::DATE) AS calendar_day
FROM merged;

SELECT CASE WHEN count(*)=0 THEN true ELSE error('An outcome feature uses non-prior history') END AS checked
FROM stay_feature_rows WHERE latest_history_day>=feature_day;
SELECT * FROM stay_feature_rows ORDER BY stay_id;
)---"
