log_step("Collinearity checks")
vif_sample <- if (nrow(stays) > fd_sample_n) slice_sample(stays, n = fd_sample_n) else stays

# trying to find collinear variables
sample_as_numeric <- vif_sample |>
  select(-contains("date"), -contains("days"), -contains("facility"),
         -any_of(c("stay_ID", "unique_identifier", "in_short_window"))) |>
  # drop columns with a ton of missingness (before the NAs are replaced below, otherwise nothing counts as missing)
  select(where(~ mean(!is.na(.x)) > vif_min_observed))

# drop observations that are the only one with their value (bc contrasts can be applied only to factors with 2 or more levels)
sample_no_na <- sample_as_numeric |>
  mutate(across(where(is.logical), as.character)) |>
  mutate(across(where(is.character), ~ replace_na(.x, "Missing"))) |>
  mutate(across(where(is.numeric), ~ replace_na(.x, 0))) |>
  mutate(across(where(is.character), as.factor))

factor_cols <- names(Filter(is.factor, sample_no_na))

# filter out rows containing rare (unique) values
for (var_name in factor_cols) {
  sample_no_na <- sample_no_na |>
    group_by(.data[[var_name]]) |>
    filter(n() >= 2) |>
    ungroup()
}
# Clean up unused factor levels left behind
sample_no_na <- droplevels(sample_no_na)

# 1. Prepare data (keep numeric as numeric, categorical as factor)
df_clean <- sample_no_na |>
  mutate(across(where(is.character), as.factor))
df_clean <- droplevels(df_clean)

# 2. Fit a model with a dummy numeric outcome (this makes it so that collinearity only depends on predictors)
df_clean$dummy_y <- rnorm(nrow(df_clean))

sort(sapply(df_clean, function(x) length(unique(x))), decreasing = TRUE)

colSums(is.na(df_clean))
df_clean <- df_clean |>
  # drop factors with 0 or 1 level
  select(!where(\(x) is.factor(x) && nlevels(x) <= 1)) |>
  mutate(across(any_of(c("birth_year", "n_stints")), \(x) as.numeric(as.character(x))))

model <- lm(dummy_y ~ ., data = df_clean, singular.ok=TRUE)
colnames(df_clean)
length(names(coef(model))[is.na(coef(model))])   # number of aliased dummy coefficients (over 1,000; the terms they belong to are listed below)

# remove aliased terms automatically & repeatedly refit until none are left
aliased_terms <- character()
repeat {
  na_coefs <- names(coef(model))[is.na(coef(model))]
  if (length(na_coefs) == 0) break
  mm <- model.matrix(model)
  new_terms <- attr(terms(model), "term.labels")[attr(mm, "assign")[match(na_coefs, colnames(mm))]]
  aliased_terms <- c(aliased_terms, unique(new_terms))
  model <- lm(dummy_y ~ ., data = select(df_clean, -all_of(aliased_terms)))
}
aliased_terms   # exact combinations of other columns

# 3. Calculate VIF
vif_values <- vif(model)
vif_table <- as_tibble(as.matrix(vif_values), rownames = "term")
if (ncol(vif_table) == 2) names(vif_table)[2] <- "GVIF"   # all-numeric model: vif() returns a plain vector
vif_table <- vif_table |> arrange(desc(GVIF))
vif_table |> print(n = Inf)   # GVIF^(1/(2*Df)) > ~2.2 is a common flag
