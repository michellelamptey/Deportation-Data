# Resample whole people together so several moves in the same stay travel
# together. These intervals describe fixed forecasts, conditional on the fits.
paired_check <- function(rows, winner) {
  selected <- filter(rows, model == winner)
  set.seed(950)
  map(c("overall","pooled"), function(baseline) {
    comparison <- filter(rows, model == baseline)
    stopifnot(identical(selected$person, comparison$person),
              identical(selected$outcome, comparison$outcome))
    differences <- selected |>
      mutate(delta = (score - outcome)^2 - (comparison$score - outcome)^2) |>
      summarise(error = sum(delta), rows = n(), .by = person)
    draws <- replicate(500L, {
      indices <- sample.int(nrow(differences), replace = TRUE)
      sum(differences$error[indices]) / sum(differences$rows[indices])
    })
    tibble(selected = winner, baseline, people = nrow(differences),
      difference = sum(differences$error) / sum(differences$rows),
      low_95 = unname(quantile(draws, 0.025)), high_95 = unname(quantile(draws, 0.975)))
  }) |> list_rbind()
}
