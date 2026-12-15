# Independent checks of source identity, model splits and predictions.
source("code/full/initialize_analysis.R")
source("code/full/load_prediction_methods.R")
out <- "outputs/full"
read_out <- function(name) read_csv(file.path(out,paste0(name,".csv")),show_col_types=FALSE)
save_table <- function(df,name) write_csv(df,file.path(out,paste0(name,".csv")))
inputs <- read_out("inputs")
stopifnot(nrow(inputs)==6L,identical(inputs$md5,unname(tools::md5sum(inputs$file))))
report <- readRDS("data/full/cleaning_report.rds")
stopifnot(!report$dev_mode,all(read_out("link_checks")$n_failing==0))
counts <- read_out("cleaning_counts")
compare_keys <- function(type,columns) {
  x <- readRDS(paste0("data/full/",type,"s_clean.rds"))
  keys <- readRDS(paste0("data/full/",type,"_keys.rds"))
  stopifnot(nrow(x)==nrow(keys),nrow(x)==last(counts[[paste0("n_",type,"s")]]))
  walk(columns,function(field) {
    stopifnot(field %in% names(x),field %in% names(keys))
    if (inherits(x[[field]],"POSIXt")) stopifnot(identical(as.numeric(x[[field]]),as.numeric(keys[[field]])))
    else stopifnot(identical(as.character(x[[field]]),as.character(keys[[field]])))
  })
}
compare_keys("stay",c("stay_ID","unique_identifier","stay_book_in_date_time","stay_book_out_date_time"))
invisible(gc())
compare_keys("stint",c("stay_ID","unique_identifier","stint_ID","book_in_date_time","book_out_date_time","detention_facility_code"))
invisible(gc())
log_step("Cleaned records and the keys used for history agree")
paths <- readRDS("data/full/paths.rds")
decisions <- read_out("definition")
windows <- read_out("window_comparison")
validation <- read_out("notebook_evaluation")
stopifnot(nrow(windows)==2,nrow(validation)==2,!any(windows$dev_mode),
    all(windows$hub_choice==decisions$hub_choice),
    all(windows$min_follow_up_days==decisions$follow_days),
    all(windows$n_test==sum(paths$partition=="test")),
    all(windows$n_valid==sum(paths$partition=="valid")))
for (w in c("long","short")) {
  subset <- if(w=="long") paths else filter(paths,short)
  for (part in c("train","valid","test")) {
    split <- readRDS(paste0("data/full/ml_",w,"_",part,".rds"))
    expected <- filter(subset,partition==part)
    stopifnot(identical(split$stay_ID,expected$stay),
        identical(split$circular_transfer,!is.na(expected$repeat_at)),!anyNA(split))
  }
  stopifnot(all(read_out(paste0("history_checks_",w))$passed))
}
rm(split,expected,subset)
invisible(gc())
# Report the number of superseded or missing training labels in the replay
# separately from the outcome-available comparisons.
targets <- c("start","center_start","all_codes","repeat_any","direct","supplied","supplied_features")
collect <- function(suffix) map_dfr(targets,function(name) {
  read_out(paste0(name,"_",suffix)) |> mutate(target=name,.before=1)
})
scores <- collect("test")
cv <- collect("validation")
flags <- collect("alerts")
coverage <- collect("coverage")
paired <- collect("comparisons")
operational <- filter(coverage,!target %in% c("supplied","supplied_features"))
stopifnot(all(operational$missing_or_late_training_labels==0L),
          all(operational$latest_history<as.Date(operational$freeze)),
          all(coverage$resolved+coverage$unknown==coverage$candidates))
for (name in targets) {
  fit <- readRDS(file.path(out,paste0(name,"_models.rds")))
  scores_saved <- readRDS(paste0("data/full/",name,"_test_probabilities.rds"))
  chosen <- filter(scores,target==name,selected)
  earlier <- filter(cv,target==name) |> arrange(brier,desc(average_precision),candidate)
  assessed <- filter(coverage,target==name,phase=="test")
  result <- metrics(scores_saved$outcome,scores_saved$score)
  cutoff <- filter(flags,target==name)
  outcome <- classify(scores_saved$outcome,scores_saved$score,fit$threshold)
  stopifnot(nrow(chosen)==1L, sum(scores$target==name)==8L,
    nrow(earlier)==11L, earlier$selected[1],fit$model==earlier$model[1],
    fit$model==chosen$model, length(fit$engines)==8L,
    identical(fit$input_hashes$md5,inputs$md5),
    assessed$resolved==chosen$resolved,assessed$positives==chosen$returns,
    isTRUE(all.equal(as.numeric(result[1,]),as.numeric(chosen[1,names(result)]),tolerance=1e-9)),
    isTRUE(all.equal(as.numeric(outcome[1,]),as.numeric(cutoff[1,names(outcome)]),tolerance=1e-9)))
}
timing <- read_out("timing_scores")
timing_fit <- readRDS(file.path(out,"starting_timing_models.rds"))
stopifnot(all(timing$model[timing$selected]==timing_fit$selected),
    all(timing$predicted>=0 & timing$predicted<=1),n_distinct(timing$model)==4L,
    all(read_out("timing_coverage")$unknown>=0L))
save_table(scores,"all_models")
save_table(cv,"all_validation")
save_table(coverage,"all_coverage")
save_table(flags,"all_threshold_results")
save_table(paired,"paired_comparisons")
overview <- filter(scores,selected) |>
  left_join(select(flags,-model),by="target",relationship="one-to-one") |>
  left_join(filter(coverage,phase=="test") |> select(target,train,candidates,unknown),by="target")
save_table(overview,"selected_models")
print(overview |> select(target,model,train,resolved,returns,roc_area,average_precision,precision,recall))
write_lines(capture.output(sessionInfo()),file.path(out,"r_session.txt"))
packages <- c("tidyverse","readr","dplyr","lubridate","ggplot2","rmarkdown","knitr","rlang",
  "car","mice","DBI","duckdb","Matrix","glmnet","foreach","doParallel","ranger","xgboost",
  "survival","yardstick","digest","ragg","scales")
save_table(tibble(package=packages,version=map_chr(packages,~as.character(packageVersion(.x)))),
  "r_packages")
notes <- c("Input file checksums", "Full data mode in cleaning and both windows",
  "Cleaned keys, facility codes and dates", "Exact split membership and outcomes",
  "Admission history dates and counts", "Same notebook test rows and original penalty paths",
  "Time-ordered outcome availability", "Selected models and saved probabilities",
  "Precision, recall and confusion counts", "Timing models and coverage")
save_table(tibble(check=notes,passed=TRUE),"verification")
log_step("All checks passed")
