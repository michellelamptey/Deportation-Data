metrics <- function(outcome, score) {
  stopifnot(length(outcome) == length(score), !anyNA(outcome),
    all(is.finite(score)), all(score >= 0 & score <= 1))
  truth <- factor(outcome, levels = c(TRUE, FALSE))
  both <- n_distinct(outcome) == 2L
  bounded <- pmax(1e-12, pmin(1 - 1e-12, score))
  tibble(resolved = length(score), returns = sum(outcome), observed = mean(outcome),
    predicted = mean(score), brier = mean((outcome - score)^2),
    log_loss = -mean(if_else(outcome, log(bounded), log1p(-bounded))),
    average_precision = if (both) yardstick::average_precision_vec(truth, score) else NA_real_,
    roc_area = if (both) yardstick::roc_auc_vec(truth, score) else NA_real_)
}

summarize_models <- function(rows, ...) {
  rows |> group_by(...) |> group_modify(~ metrics(.x$outcome, .x$score)) |> ungroup()
}

classify <- function(outcome, score, cutoff) {
  flag <- score >= cutoff
  hit <- sum(flag & outcome)
  tibble(cutoff, flagged = sum(flag), correct_flags = hit,
    false_flags = sum(flag & !outcome), missed = sum(!flag & outcome),
    true_negatives = sum(!flag & !outcome), accuracy = mean(flag == outcome),
    always_no = mean(!outcome), precision = if (any(flag)) hit / sum(flag) else NA_real_,
    recall = hit / sum(outcome), specificity = mean(!flag[!outcome]),
    f1 = 2 * hit / (sum(outcome) + sum(flag)))
}
