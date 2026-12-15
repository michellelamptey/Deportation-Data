# test AUC of the chosen version (imputed: all test rows; complete case: complete test rows)
auc_imp_test <- auc(test$circular_transfer,
                    as.numeric(predict(fit_imp, x_imp$test, s = "lambda.1se", type = "response")))
if (use_imputed) {
  auc_test <- auc_imp_test
  ml_data  <- list(train = train_impute, valid = valid_impute, test = test_impute)
} else {
  auc_test <- auc(test_cc$circular_transfer,
                  as.numeric(predict(fit_cc, x_cc$test, s = "lambda.1se", type = "response")))
  ml_data  <- list(train = train_cc, valid = valid_cc, test = test_cc)
}

chosen_fit <- if(use_imputed) fit_imp else fit_cc
chosen_matrix <- if(use_imputed) x_imp$test else x_cc$test
prob <- as.numeric(predict(chosen_fit,chosen_matrix,s="lambda.1se",type="response"))
stopifnot(all(is.finite(prob)),length(prob)==nrow(ml_data$test))
source("code/full/load_prediction_methods.R",local=TRUE)
summary_metrics <- metrics(ml_data$test$circular_transfer,prob)
saveRDS(list(fit=chosen_fit,medians=train_medians,columns=colnames(chosen_matrix),
  facilities=keep_facilities,levels=map(select(ml_data$train,where(is.factor)),levels),
  imputed=use_imputed,cutoff=val_date,window=window),
  file.path("outputs/full",paste0(window,"_selected_glmnet.rds")))
write_csv(summary_metrics,file.path("outputs/full",paste0(window,"_glmnet_scores.csv")))
write_csv(tibble(penalty=chosen_fit$lambda,cv_auc=chosen_fit$cvm,cv_se=chosen_fit$cvsd,
  selected=chosen_fit$lambda==chosen_fit$lambda.1se),
  file.path("outputs/full",paste0(window,"_cv.csv")))
print(summary_metrics)
ml_files <- map_chr(names(ml_data), \(part) {
  path <- file.path(data_dir, paste0("ml_", window, "_", part, suffix, ".rds"))
  saveRDS(ml_data[[part]], path,compress=FALSE)
  path
})
ml_files

results <- tibble(
  window = window, dev_mode = dev_mode,
  n_stays = nrow(train)+nrow(valid)+nrow(test), circular_rate=mean(c(train$circular_transfer,valid$circular_transfer,test$circular_transfer)),
  hub_choice = hub_choice, min_follow_up_days = as.numeric(min_follow_up, "days"),
  n_train = nrow(train), n_valid = nrow(valid), n_test = nrow(test),
  direct_return_labels = label_counts$resolved, direct_return_positives = label_counts$positives,
  auc_cc_valid = auc_cc_valid, auc_imp_valid_same = auc_imp_valid_same,
  auc_imp_valid_all = auc_imp_valid_all, use_imputed = use_imputed,
  auc_test = auc_test, auc_imp_test = auc_imp_test)
saveRDS(results, file.path(data_dir, paste0("results_", window, suffix, ".rds")))
write_csv(results,file.path("outputs/full",paste0("results_",window,".csv")))

# manifest
manifest <- list(
  protocol = "stay-level circular transfer; history rates from recorded-code direct returns, as of book-in",
  window = window, extract_date = data_end, min_follow_up_days = as.numeric(min_follow_up, "days"),
  hub_choice = hub_choice, split = c(validation_from = format(val_date), test_from = format(split_date)),
  early_history_fallback = EARLY_FALLBACK, pooling_strengths = POOLING,
  seed = SEED, R_version = R.version.string,
  package_versions = vapply(c("DBI", "duckdb", "glmnet", "dplyr"), \(p) as.character(utils::packageVersion(p)), character(1)),
  label_counts = label_counts, history_checks = history_checks,
  file_sha256 = setNames(vapply(ml_files, file_sha256, character(1)), basename(ml_files)),
  validation_status = paste("Imputation decision:", decision_reason))
saveRDS(manifest, file.path(data_dir, paste0("data_loading_summary_", window, suffix, ".rds")))
