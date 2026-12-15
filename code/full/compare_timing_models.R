compare_timing <- function(cohorts, output_dir) {
  edges <- as_datetime(c("2024-09-01","2025-01-01","2025-05-01","2025-08-01"))
  earlier <- map(3L, ~ timing_fold(cohorts, edges[.x], edges[.x+1L], cohorts$test_start,
                                    "validation", output_dir))
  valid <- list_rbind(map(earlier, "scores")) |> summarize_models(phase, period, horizon, model)
  winner <- valid |> filter(horizon == 151L) |> arrange(brier, desc(average_precision)) |>
    slice_head(n = 1) |> pull(model)
  test <- timing_fold(cohorts, cohorts$test_start, cohorts$boundary, cohorts$boundary,
    "test", output_dir, winner)
  held <- summarize_models(test$scores, phase, period, horizon, model)
  results <- bind_rows(valid, held) |> mutate(selected = model == winner)
  coverage <- bind_rows(list_rbind(map(earlier, "coverage")), test$coverage) |>
    left_join(bind_rows(list_rbind(map(earlier, "scores")), test$scores) |>
        filter(model == winner) |> count(phase, freeze, horizon, period, name = "resolved"),
      by = c("phase", "freeze", "horizon", "period")) |>
    mutate(resolved = coalesce(resolved, 0L), unknown = mature - resolved)
  stopifnot(all(coverage$unknown >= 0L))
  save_table(coverage, "timing_coverage")
  save_table(results, "timing_scores")
  print(filter(results, selected), width = Inf)
}
cohorts <- load_cohorts("start")
stopifnot(read_csv("outputs/full/definition.csv",show_col_types=FALSE)$follow_days==151L)
compare_timing(cohorts,"outputs/full")
