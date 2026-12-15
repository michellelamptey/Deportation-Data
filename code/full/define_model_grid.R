# Fixed candidate list. Select with earlier predictions only. Every engine is
# trained here in R. Previous model objects and precomputed scores are excluded.
candidates <- tribble(
  ~model,           ~setting,        ~size,
  "overall",        "constant",         0,
  "pooled",         "history",          0,
  "ridge",          "penalty",       0.03,
  "elastic_net",    "penalty",      0.002,
  "elastic_net",    "penalty",       0.01,
  "curved_net",     "penalty",      0.002,
  "curved_net",     "penalty",       0.01,
  "random_forest",  "node",            30,
  "random_forest",  "node",           100,
  "extra_trees",    "node",            30,
  "extra_trees",    "node",           100,
  "xgboost",        "depth",            2,
  "xgboost",        "depth",            3
) |> mutate(candidate = row_number())

logistic_inputs <- function(x, curved) {
  if (curved) {
    rates <- select(x, ends_with("_rate"))
    # Fixed bends allow slopes to change as historical rates increase.
    bends <- map(c(0.05, 0.15), function(point) {
      rates |> transmute(across(everything(), ~ pmax(.x - point, 0),
                                .names = paste0("{.col}_above_", point)))
    })
    x <- bind_cols(x, list_cbind(bends))
  }
  as.matrix(x)
}
