compare_models <- function(cohorts, target, output_dir, input_hashes) {
  message("Comparing models for ", target)
  validation <- folds_for(cohorts, target)
  earlier <- map(validation, ~score_candidates(.x, candidates)$scores |> select(fold,candidate,model,outcome,score)) |> list_rbind()
  validation_info <- map(validation,"info")
  rm(validation)
  invisible(gc())
  tuned <- summarize_models(earlier, candidate, model) |>
    left_join(candidates, by = c("candidate","model")) |>
    arrange(brier, desc(average_precision), candidate)
  chosen <- tuned |> slice_head(n = 1L, by = model)
  winner <- chosen$model[1]
  # A secondary threshold is chosen only on validation for the balance of
  # recall and precision. It never determines which probability model wins.
  earlier_winner <- filter(earlier, candidate == chosen$candidate[1])
  thresholds <- map(c(0.025,0.05,0.075,0.10,0.15,0.20,0.30,0.40,0.50),
    ~ classify(earlier_winner$outcome, earlier_winner$score, .x)) |>
    list_rbind() |> arrange(desc(f1), desc(cutoff))
  cutoff <- thresholds$cutoff[1]
  specifications <- select(chosen, all_of(names(candidates)))

  # Freeze the decisions before fitting the final models or scoring the test set.
  write_csv(mutate(tuned, selected = candidate == chosen$candidate[1]),
            file.path(output_dir, paste0(target, "_validation.csv")))
  assessment <- folds_for(cohorts, target, testing = TRUE)[[1]]
  final <- score_candidates(assessment, specifications, TRUE)
  bundle <- list(input_hashes = input_hashes, target = target, model = winner,
    threshold = cutoff, cutoff_time = assessment$info$freeze, specifications = specifications,
    predictors = names(assessment$x), engines = final$engines)
  path <- file.path(output_dir, paste0(target, "_models.rds"))
  write_rds(bundle, path, compress = "gz")
  saved <- read_rds(path)
  for (index in seq_len(nrow(specifications))) {
    spec <- saved$specifications[index, ]
    check <- predict_one(spec, saved$engines[[spec$model]], assessment$new, assessment$holdout$pooled)
    original <- filter(final$scores, model == spec$model)$score
    stopifnot(isTRUE(all.equal(as.numeric(check), as.numeric(original), tolerance = 1e-10)))
  }
  selected <- filter(final$scores, model == winner)
  saveRDS(selected |> select(outcome,score),file.path("data/full",paste0(target,"_test_probabilities.rds")))
  results <- summarize_models(final$scores, model) |>
    left_join(select(chosen, model, validation_brier = brier), by = "model") |>
    mutate(selected = model == winner) |> arrange(brier)
  outcomes <- classify(selected$outcome, selected$score, cutoff)
  by_period <- selected |> mutate(month = floor_date(date, "month")) |> summarize_models(month)
  groups <- selected |>
    mutate(history = case_when(support == 0 ~ "none", support < 20 ~ "1-19", TRUE ~ "20+")) |>
    summarize_models(history)
  # Keep identical predictions in the same calibration group.
  calibration <- selected |>
    mutate(band = ceiling(5 * cume_dist(score))) |>
    summarise(count = n(), returns = sum(outcome), predicted = mean(score), observed = mean(outcome), .by = band) |>
    arrange(band)
  list(test = results, thresholds = thresholds, alerts = mutate(outcomes, model = winner),
    coverage = bind_rows(validation_info, assessment$info),
    hold_by_origin = summarize_models(selected, hold),
    person_overlap = summarize_models(selected, seen_in_train),
    calibration = calibration, support = groups, months = by_period,
    comparisons = paired_check(final$scores, winner),
    validation_by_fold = earlier |> semi_join(chosen, by = "candidate") |> summarize_models(model, fold))
}
