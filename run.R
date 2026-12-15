# From the extracted root: Rscript run.R [check|full|maps|install]
# In Positron: source("run.R") runs the full workflow.
run_study <- function(mode = "full") {
  stopifnot(mode %in% c("full","check","maps","install"),
            file.exists("code/check_requirements.R"))
  source("code/check_requirements.R", local=TRUE)
  if (mode == "install") return(invisible(NULL))
  stage <- function(task, ..., folder="full") {
    script <- file.path("code",folder,paste0(task,".R"))
    message("Running ",script," ",paste(c(...),collapse=" "))
    status <- system2(file.path(R.home("bin"),"Rscript"),
                      c("--vanilla",script,...))
    if (status != 0L) stop("Failed at ",script)
  }
  if (mode != "maps") {
    stage("check_inputs_and_models",folder=".")
    if (mode == "check") return(invisible(TRUE))
    stage("import_stays_and_stints")
    stage("execute_ordered_tasks","clean")
    stage("reconstruct_facility_paths")
    stage("identify_starting_centers")
    for (period in c("long","short")) {
      stage("compute_prior_history",period)
      stage("execute_ordered_tasks","admission",period)
    }
    stage("validate_lasso_predictions")
    for (target in c("start","center_start","all_codes","repeat_any","direct",
                     "supplied","supplied_features"))
      stage("train_and_evaluate_target",target)
    stage("estimate_time_to_return")
    stage("verify_splits_and_predictions")
    dir.create("data/full/descriptives",recursive=TRUE,showWarnings=FALSE)
    stage("summarize_stays_and_stints",folder="descriptive")
    stage("plot_distributions_and_missingness",folder="descriptive")
    for (task in c("extract_facility_names","count_eventual_returns",
                   "rank_facilities_and_routes","plot_eventual_returns"))
      stage(task,folder="eventual")
  }
  stage("draw_reference_maps",folder=".")
  message("Completed ",mode)
}
arguments <- commandArgs(TRUE)
run_study(if (sys.nframe() == 0L && length(arguments)) arguments[1] else "full")
