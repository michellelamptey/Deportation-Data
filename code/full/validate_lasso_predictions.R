# Reopen every fitted notebook model. Rebuild the design from the saved
# splits to confirm the same rows, columns and probabilities on disk.
source("code/full/initialize_analysis.R")
source("code/full/load_prediction_methods.R")
source("code/full/load_label_queries.R")
suppressPackageStartupMessages(library(glmnet))
out <- "outputs/full"
check_window <- function(window) {
  info <- readRDS(paste0("data/full/results_",window,".rds"))
  model <- readRDS(file.path(out,paste0(window,"_selected_glmnet.rds")))
  bundle <- readRDS(paste0("data/full/data_loading_summary_",window,".rds"))
  stopifnot(!info$dev_mode, model$window==window,model$imputed==info$use_imputed,
      all(bundle$history_checks$passed),model$fit$glmnet.fit$jerr==0L)
  for (file in names(bundle$file_sha256))
    stopifnot(file_sha256(file.path("data/full",file))==bundle$file_sha256[[file]])
  sets <- c("train","valid","test")
  data <- map(set_names(sets),function(set) readRDS(paste0("data/full/ml_",window,"_",set,".rds")))
  for (set in sets) stopifnot(!anyDuplicated(data[[set]]$stay_ID))
  stopifnot(!anyDuplicated(unlist(map(data,"stay_ID"),use.names=FALSE)))
  # The original design binds the three splits before making indicator
  # columns. Preserve its full level order, including months absent in a split.
  schema <- bind_rows(map(data, ~slice_head(.x,n=0)))
  model$levels <- map(select(schema,where(is.factor)),levels)
  model$fields <- setdiff(names(schema),c("stay_ID","circular_transfer"))
  score_set <- function(set) {
    values <- bind_rows(schema,data[[set]])
    x <- values |> select(-stay_ID,-circular_transfer) |>
      select(where(function(z) !is.factor(z) || nlevels(z)>1L))
    mm <- Matrix::sparse.model.matrix(~ . - 1,data=x)
    stopifnot(all(model$columns %in% colnames(mm)))
    tibble(stay=values$stay_ID,outcome=values$circular_transfer,
      score=as.numeric(predict(model$fit,mm[,model$columns,drop=FALSE],s="lambda.1se",type="response")))
  }
  valid <- score_set("valid")
  test <- score_set("test")
  # Use the same validation rule as the comparisons. No test labels choose the cut.
  grid <- map(c(.025,.05,.075,.10,.15,.20,.30,.40,.50),
    function(value) classify(valid$outcome,valid$score,value)) |>
    list_rbind() |> arrange(desc(f1),desc(cutoff))
  main <- metrics(test$outcome,test$score)
  stopifnot(abs(main$roc_area-info$auc_test)<1e-8)
  saveRDS(model,file.path(out,paste0(window,"_selected_glmnet.rds")))
  training_rate <- mean(data$train$circular_transfer)
  data_sizes <- readRDS(paste0("data/full/pre_fit_",window,".rds"))
  available <- names(data_sizes$train)[colMeans(is.na(data_sizes$train))<=0.50]
  complete <- map_dfr(sets,function(part) {
    complete <- complete.cases(select(data_sizes[[part]],all_of(available)))
    tibble(window,part,total=length(complete),complete_rows=sum(complete),
      complete_returns=sum(data_sizes[[part]]$circular_transfer[complete]))
  })
  write_csv(complete,file.path(out,paste0(window,"_complete_counts.csv")))
  for (version in c("imputed","complete")) {
    if (version=="complete" && is.na(info$auc_cc_valid)) next
    fit <- readRDS(file.path(out,paste0(window,"_",version,"_fit.rds")))
    stopifnot(fit$glmnet.fit$jerr==0L,fit$lambda.1se %in% fit$lambda, length(fit$lambda)>17L)
  }
  write_csv(grid,file.path(out,paste0(window,"_thresholds.csv")))
  saveRDS(test,paste0("data/full/",window,"_holdout.rds"))
  list(summary=bind_cols(tibble(window,training_rate,validation_auc=metrics(valid$outcome,valid$score)$roc_area,
      columns=length(model$columns),nonzero=model$fit$nzero[match(model$fit$lambda.1se,model$fit$lambda)] |> unname(),
      penalty=model$fit$lambda.1se),main,
      classify(test$outcome,test$score,grid$cutoff[1])),
    test=test,baseline=mutate(metrics(test$outcome,rep(training_rate,nrow(test))),window=window))
}
assess <- map(c("long","short"),check_window)
stopifnot(identical(assess[[1]]$test$stay,assess[[2]]$test$stay),
          identical(assess[[1]]$test$outcome,assess[[2]]$test$outcome))
main <- list_rbind(map(assess,"summary")) |>
  mutate(selected_by_validation=validation_auc==max(validation_auc))
write_csv(main,file.path(out,"notebook_evaluation.csv"))
write_csv(list_rbind(map(assess,"baseline")),file.path(out,"notebook_baselines.csv"))
print(main,width=Inf)
