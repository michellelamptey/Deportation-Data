# helper functions
ice_assert <- function(condition, message) {
  if (!isTRUE(condition)) stop(message, call. = FALSE)
  invisible(TRUE)
}

file_sha256 <- function(path) {
  ice_assert(file.exists(path) && !dir.exists(path), paste("File does not exist:", path))
  digest::digest(file = path, algo = "sha256")
}

ice_connect <- function(threads = THREADS, memory_limit = MEMORY_LIMIT) {
  connection <- DBI::dbConnect(duckdb::duckdb(), dbdir = ":memory:", bigint = "numeric")
  DBI::dbExecute(connection, paste0("SET threads = ", as.integer(threads)))
  DBI::dbExecute(connection, paste0("SET memory_limit = ", DBI::dbQuoteString(connection, memory_limit)))
  # needs DuckDB's ICU extension; R date-times are registered as plain UTC timestamps, so the run does not depend on it
  tryCatch(DBI::dbExecute(connection, "SET TimeZone = 'UTC'"),
           error = function(e) message("DuckDB time zone not set (ICU extension unavailable); timestamps are plain UTC"))
  DBI::dbExecute(connection, "SET preserve_insertion_order = false")
  connection
}

ice_normalise_frame <- function(frame) {
  for (name in names(frame)) {
    if (inherits(frame[[name]], "integer64")) frame[[name]] <- as.numeric(frame[[name]])
    if (inherits(frame[[name]], "POSIXt")) {
      frame[[name]] <- as.POSIXct(as.numeric(frame[[name]]), origin = "1970-01-01", tz = "UTC")
    }
  }
  frame
}

ice_strip_cli_mode <- function(sql) {
  lines <- strsplit(sql, "\n", fixed = TRUE)[[1]]
  lines <- lines[!grepl("^\\s*\\.mode\\s+\\S+\\s*$", lines, perl = TRUE)]
  ice_assert(!any(grepl("^\\s*\\.", lines, perl = TRUE)), "Unexpected DuckDB CLI directive")
  paste(lines, collapse = "\n")
}

# the whole read_csv(...) becomes the cleaned table
ice_label_sql <- function() {
  sql <- LABEL_SQL
  replacements <- c(
    "read_csv('data/processed/detention-stints-latest-*.csv', all_varchar=true, header=true, delim=',')" = "stints_clean",
    "read_csv('data/processed/detention-stays-latest_*.csv', all_varchar=true, header=true, delim=',')" = "stays_clean"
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
  DBI::dbGetQuery(connection, sql)
}
# cleaned tables, with only the columns SQL reads (factors back to text for DuckDB)
as_sql_table <- function(df, cols) df |> select(all_of(cols)) |> mutate(across(where(is.factor), as.character))
stint_sql_cols <- c("stay_ID", "unique_identifier", "stint_ID", "detention_facility_code",
                    "book_in_date_time", "book_out_date_time", "stay_book_in_date_time",
                    "stay_book_out_date_time", "detention_release_reason", "duplicate_drop_row",
                    "file_original", "sheet_original", "row_original")
stay_sql_cols  <- c("stay_ID", "unique_identifier", "stay_book_in_date_time", "stay_book_out_date_time",
                    "stay_release_reason", "stay_release_reason_simple", "n_stints")
