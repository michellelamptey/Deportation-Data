# Execute the supplied DuckDB transformations through the R package. This
# isolates large temporary tables from the model matrix and the cleaning job.
source("code/full/initialize_analysis.R")
source("code/full/load_label_queries.R")
window <- commandArgs(trailingOnly=TRUE)[1]
stopifnot(window %in% c("long","short"))
data_dir <- "data/full"
stays <- readRDS("data/full/stay_keys.rds")
stints <- readRDS("data/full/stint_keys.rds")
paths <- readRDS("data/full/paths.rds")
if (window == "short") {
  stays <- filter(stays,in_short_window)
  paths <- filter(paths,short)
  stints <- semi_join(stints,select(stays,stay_ID),by="stay_ID")
}
stopifnot(identical(paths$stay, stays$stay_ID))
log_step("Rebuilding ",window," labels for ",nrow(stays)," stays")
con <- ice_connect(THREADS,MEMORY_LIMIT)
duckdb::duckdb_register(con,"stints_clean",as_sql_table(stints,stint_sql_cols))
duckdb::duckdb_register(con,"stays_clean",as_sql_table(stays,stay_sql_cols))
label_dir <- file.path(data_dir,paste0("direct_return_",window))
dir.create(label_dir,showWarnings=FALSE)
set_sql_path <- function(name,path) {
  DBI::dbExecute(con,paste("SET VARIABLE",name,"=",DBI::dbQuoteString(con,normalizePath(path,winslash="/"))))
}
set_sql_path("label_output_dir",label_dir)
# Release the source and visit tables as soon as the original SQL no longer
# needs them. They remain reproducible from the two registered R tables.
sql <- ice_label_sql()
sql <- sub("CREATE TEMP TABLE start_groups","DROP TABLE source_stints; CREATE TEMP TABLE start_groups",sql,fixed=TRUE)
sql <- sub("CREATE TEMP TABLE visits","DROP TABLE retained; CREATE TEMP TABLE visits",sql,fixed=TRUE)
sql <- sub("CREATE TEMP TABLE assessed","DROP TABLE start_groups; CREATE TEMP TABLE assessed",sql,fixed=TRUE)
label_summary <- ice_run_sql(con,sql,THREADS,MEMORY_LIMIT)
print(label_summary)
label_counts <- DBI::dbGetQuery(con,"SELECT count(*) AS arrivals, count(direct_return) AS resolved, count_if(direct_return) AS positives FROM assessed")
direct_by_stay <- DBI::dbGetQuery(con,"SELECT stay_id, bool_or(direct_return) AS hit FROM assessed GROUP BY stay_id")
conflicts <- sum(direct_by_stay$hit & is.na(paths$any_at[match(direct_by_stay$stay_id,paths$stay)]),na.rm=TRUE)
stopifnot(conflicts==0)
DBI::dbDisconnect(con,shutdown=TRUE)
rm(direct_by_stay,stints)
invisible(gc())
log_step("Calculating ",window," histories")
con <- ice_connect(THREADS,MEMORY_LIMIT)
duckdb::duckdb_register(con,"stay_first_codes",paths |>
  transmute(stay_id=stay,person_id=person,stay_start=begin,first_code=origin))
set_sql_path("label_path",file.path(label_dir,"ice_direct_return_labels.parquet"))
stay_features <- ice_normalise_frame(ice_run_sql(con,FEATURE_SQL,THREADS,MEMORY_LIMIT))
events <- DBI::dbGetQuery(con,"SELECT person_id, destination_code, arrived_at FROM events")
DBI::dbDisconnect(con,shutdown=TRUE)
# Two indexed cumulative-count lookups implement the original strict earlier
# time condition. Whole-second key spacing is checked for exact representation.
prior_count <- function(event_key, query_key, lookback = NULL) {
  all_keys <- unique(c(event_key,query_key))
  event_time <- as.numeric(events$arrived_at)
  query_time <- as.numeric(stay_features$stay_start)
  span <- max(event_time,query_time)-min(event_time,query_time)+365*86400
  stopifnot(!anyNA(event_time),!anyNA(query_time),all(event_time==floor(event_time)),
            max(query_time,event_time)+span*(length(all_keys)+1)<2^53)
  event_time <- sort(event_time+span*match(event_key,all_keys),method="radix")
  query <- query_time+span*match(query_key,all_keys)
  lower <- if(is.null(lookback)) min(query_time)-1+span*match(query_key,all_keys) else query-lookback*86400
  findInterval(query,event_time,left.open=TRUE) - findInterval(lower,event_time,left.open=TRUE)
}
stay_features$destination_arrivals_30d <- prior_count(events$destination_code,stay_features$first_code,30)
stay_features$previous_person_arrivals <- prior_count(events$person_id,stay_features$person_id)
rm(events)
saveRDS(list(stay_features=stay_features,label_summary=label_summary,label_counts=label_counts,
   conflicts=conflicts),file.path(data_dir,paste0("history_",window,".rds")),compress=FALSE)
log_step("Complete ",window," history")
