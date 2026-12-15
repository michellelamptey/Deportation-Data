library(tidyverse)
library(lubridate)
library(DBI)
library(duckdb)
library(glmnet)

stays  <- readRDS(file.path(data_dir, paste0("stays_clean", suffix, ".rds")))
stopifnot(!dev_mode)
report <- readRDS(file.path(data_dir, paste0("cleaning_report", suffix, ".rds")))

# the short window is a filter on the long one
if (window == "short") {
  stays  <- filter(stays, in_short_window)

}
print(nrow(stays))
