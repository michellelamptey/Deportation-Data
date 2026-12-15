# the variables with the most missingness (with all ~70 columns, md.pattern prints hundreds of pages)
missing_vars <- c("religion", "initial_bond_set_amount", "case_threat_level", "msc_charge", "ethnicity", "felon", "departure_country", "final_charge", "final_order_date")

# using a small sample for ease of debugging
sample <- stays |> slice_sample(n = min(1000, nrow(stays)))
pattern_counts <- function(rows) {
  rows |> select(any_of(missing_vars)) |> mutate(across(everything(),is.na)) |>
    count(across(everything()),sort=TRUE)
}
print(pattern_counts(sample),n=20)
patterns <- pattern_counts(stays)
write_csv(patterns,"outputs/full/missingness_patterns.csv")
print(patterns,n=20)
patterns |> slice_head(n=15) |> mutate(pattern=row_number()) |>
  pivot_longer(any_of(missing_vars)) |>
  ggplot(aes(name,factor(pattern),fill=value)) + geom_tile(color="white") +
  scale_fill_manual(values=c("FALSE"="#E6E6E6","TRUE"="#6A2732"),labels=c("Observed","Missing")) +
  theme_minimal() + theme(axis.text.x=element_text(angle=45,hjust=1)) +
  labs(x=NULL,y="Pattern by frequency",fill=NULL)
complete_rows <- complete.cases(select(sample, any_of(missing_vars)))
















stays_cleaned_omit <- sample[!complete_rows,]
stays_cleaned_fullobs <- sample[complete_rows,]
c(fully_observed = nrow(stays_cleaned_fullobs), omitted = nrow(stays_cleaned_omit))

results_table <- matrix(nrow=2, ncol=2)
colnames(results_table) <- c("Fully observed variables", "Omitted sample")
rownames(results_table) <- c("n_stays", "final_order_before_book_in")

# print pretty
results_table["n_stays",] <- c(
  mean(stays_cleaned_fullobs$n_stays),
  mean(stays_cleaned_omit$n_stays) )

results_table["final_order_before_book_in",] <- c(
  mean(stays_cleaned_fullobs$final_order_before_book_in, na.rm = TRUE),
  mean(stays_cleaned_omit$final_order_before_book_in, na.rm = TRUE) )

results_table <- round(results_table,2)

knitr::kable(results_table, "simple")
