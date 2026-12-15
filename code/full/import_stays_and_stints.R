# Launch from the project root. Use just the original six source files.
source("code/full/initialize_analysis.R")
stay_files <- file.path("data/processed", sprintf("detention-stays-latest_%02d.csv", 1:2))
stint_files <- file.path("data/processed", sprintf("detention-stints-latest-%02d.csv", 1:4))
stopifnot(all(file.exists(c(stay_files, stint_files))))
# A single bond date is recorded as an equals sign. It is an invalid date.
na_strings <- c("", "NA", "N/A", "Unknown", "MISSING", "-", "=")
read_original <- function(path) {
  log_step("Reading ", basename(path))
  fields <- names(read_csv(path, n_max = 0, show_col_types = FALSE))
  types <- map(fields, function(field) {
    if (str_detect(field, "date_time")) return(col_datetime("%Y-%m-%d %H:%M:%S UTC"))
    if (str_ends(field, "_date")) return(col_date())
    if (str_detect(field, "^duplicate_|^final_order_before_book_in")) return(col_logical())
    if (str_detect(field, "^federal_court_circuit") && !str_ends(field,"_first")) return(col_character())
    if (str_detect(field, "^n_stints$|^birth_year$|amount$|^case_threat_level$|^age_at_|length_days$|^row_original$|^n_stays$|^core_based_statistical_area_code|^federal_court_circuit")) return(col_double())
    col_character()
  }) |> set_names(fields)
  rows <- read_csv(path, col_types = do.call(cols, types), na = na_strings, num_threads = 6L,
                   show_col_types = FALSE, name_repair = "check_unique", progress = FALSE)
  issues <- problems(rows)
  if (nrow(issues)) {
    print(issues |> count(col, expected) |> mutate(field = fields[col]))
    # If a code has a non-numeric value, preserve it as text, never lose it.
    stopifnot(all(str_detect(fields[issues$col], "code|circuit|threat")))
    for (field in unique(fields[issues$col])) {
      rows[[field]] <- read_csv(path, col_select = all_of(field),
        col_types = cols(.default = col_character()), na = na_strings, progress = FALSE)[[1]]
    }
  }
  rows
}
stays <- map(stay_files,read_original) |> list_rbind()
stopifnot(!anyNA(stays$stay_ID), !anyDuplicated(stays$stay_ID))
n_raw <- nrow(stays)
extract_date <- max(as.Date(stays$stay_book_in_date_time), na.rm = TRUE)
stays <- stays |> filter(as.Date(stay_book_in_date_time) >= as.Date("2022-10-01"),
                            as.Date(stay_book_in_date_time) <= extract_date - 30L) |>
  mutate(in_short_window = as.Date(stay_book_in_date_time) >= as.Date("2025-01-20"))
log_step("Retained ", nrow(stays), " of ", n_raw, " stays. Extract date ", extract_date)
saveRDS(stays, "data/full/window_stays.rds", compress=FALSE)
counts <- list()
for (i in seq_along(stint_files)) {
  rows <- read_original(stint_files[i])
  before <- nrow(rows)
  rows <- semi_join(rows,select(stays, stay_ID),by="stay_ID")
  counts[[i]] <- tibble(file=basename(stint_files[i]), raw=before, in_window=nrow(rows),
    flagged=sum(rows$duplicate_drop_row,na.rm=TRUE),
    additional=sum(!coalesce(rows$duplicate_drop_row,FALSE) &
      (coalesce(rows$duplicate_likely,FALSE) | coalesce(rows$duplicate_likely_sameday,FALSE))))
  print(counts[[i]])
  # Preserve flags until reconciliation. Some sources mark both sides of a duplicate.
  saveRDS(rows, sprintf("data/full/window_stints_%02d.rds",i), compress=FALSE)
  rm(rows)
  invisible(gc())
}
counts <- list_rbind(counts)
write_csv(counts, "outputs/full/row_counts_by_file.csv")
saveRDS(list(raw=n_raw, extract_date=extract_date, counts=counts), "data/full/ingest.rds")
files <- c(stay_files,stint_files)
write_csv(tibble(file=files,size=file.size(files),md5=unname(tools::md5sum(files))),
          "outputs/full/inputs.csv")
log_step("Finished original file import")
