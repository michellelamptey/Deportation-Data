# AUC = prob that a random circular stay gets a higher score than a random non-circular stay
auc <- function(y, p) {
  y <- as.numeric(y); r <- rank(p); n1 <- sum(y == 1); n0 <- sum(y == 0)
  if (n1 == 0 || n0 == 0) return(NA_real_)
  (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

# one model matrix for several data sets to ensure they all get the same dummy cols
make_x <- function(dfs) {
  combined <- bind_rows(dfs,.id="part") |>
    select(where(function(x) !is.factor(x) || nlevels(droplevels(x))>1))
  # A sparse representation preserves the same dummy columns at full scale.
  design <- Matrix::sparse.model.matrix(~ . - 1,data=select(combined,-part,-stay_ID,-circular_transfer))
  stopifnot(nrow(design)==nrow(combined))
  map(set_names(names(dfs)),function(partition) design[combined$part==partition,,drop=FALSE])
}
# Five-fold AUC selection with the original one-standard-error rule.
fit_glmnet <- function(x,y) {
  log_step("Cross-validation on ",nrow(x)," stays and ",ncol(x)," design columns")
  # Fit the original automatic penalty path. Parallelism changes only how
  # the five independent training folds are scheduled. Protect the RNG seed.
  jobs <- if (nrow(x)>500000) 3L else if (nrow(x)>150000) 5L else 1L
  if (jobs>1L) {
    workers <- parallel::makePSOCKcluster(jobs)
    on.exit({parallel::stopCluster(workers); foreach::registerDoSEQ()})
    parallel::clusterCall(workers,function(libs) {
      .libPaths(libs)
      suppressPackageStartupMessages(library(glmnet))
      TRUE
    },.libPaths())
    doParallel::registerDoParallel(workers)
  }
  set.seed(SEED)
  fit <- cv.glmnet(x,as.numeric(y),family="binomial",type.measure="auc",nfolds=5,
    parallel=jobs>1L)
  stopifnot(fit$glmnet.fit$jerr==0L)
  fit


}

# imputed model
checkpoint <- file.path(data_dir,paste0("pre_fit_",window,".rds"))
saveRDS(list(train=train,valid=valid,test=test,train_impute=train_impute,
  valid_impute=valid_impute,test_impute=test_impute,medians=train_medians),
  checkpoint,compress=FALSE)
invisible(gc())
x_imp <- make_x(list(train=train_impute,valid=valid_impute,test=test_impute))
set.seed(SEED)
fit_imp <- fit_glmnet(x_imp$train, train_impute$circular_transfer)
saveRDS(fit_imp, file.path("outputs/full",paste0(window,"_imputed_fit.rds")))
p_valid_imp <- as.numeric(predict(fit_imp, x_imp$valid, s = "lambda.1se", type = "response"))

# complete-case model: predictors with <= cc_max_na missing in training, rows with 0 missing
cc_vars <- names(train)[colMeans(is.na(train)) <= cc_max_na]
train_cc <- train |> select(all_of(cc_vars)) |> drop_na()
valid_complete <- complete.cases(select(valid, all_of(cc_vars)))
valid_cc <- valid |> select(all_of(cc_vars)) |> filter(valid_complete)
test_cc  <- test  |> select(all_of(cc_vars)) |> drop_na()

cc_possible <- nrow(train_cc) >= min_cc_rows && sum(train_cc$circular_transfer) >= min_cc_pos &&
               nrow(valid_cc) >= min_cc_rows && sum(valid_cc$circular_transfer) >= min_cc_pos
c(train_complete = nrow(train_cc), valid_complete = nrow(valid_cc),
  valid_complete_positives = sum(valid_cc$circular_transfer))

if (cc_possible) {
  x_cc   <- make_x(list(train = train_cc, valid = valid_cc, test = test_cc))
  set.seed(SEED)
  fit_cc <- fit_glmnet(x_cc$train, train_cc$circular_transfer)
  saveRDS(fit_cc,file.path("outputs/full",paste0(window,"_complete_fit.rds")))
  auc_cc_valid       <- auc(valid_cc$circular_transfer,
                            as.numeric(predict(fit_cc, x_cc$valid, s = "lambda.1se", type = "response")))
  auc_imp_valid_same <- auc(valid$circular_transfer[valid_complete], p_valid_imp[valid_complete])
  use_imputed <- auc_imp_valid_same >= auc_cc_valid - auc_tolerance
  decision_reason <- "validation AUC comparison on complete rows"
} else {
  auc_cc_valid <- NA_real_; auc_imp_valid_same <- NA_real_
  use_imputed <- TRUE
  decision_reason <- "too few complete validation rows or positives for a fair comparison"
}
auc_imp_valid_all <- auc(valid$circular_transfer, p_valid_imp)

tibble(model = c("complete case", "imputed (same complete rows)", "imputed (all validation rows)"),
       validation_auc = c(auc_cc_valid, auc_imp_valid_same, auc_imp_valid_all))
c(use_imputed = use_imputed, reason = decision_reason)
