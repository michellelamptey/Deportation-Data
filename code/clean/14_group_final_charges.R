stays |> count(final_charge, sort = TRUE)

add_charge_group <- function(df) {
  df |>
    mutate(
      charge_group = case_when(
        is.na(final_charge) ~ "No charge recorded",
        str_detect(final_charge, regex("PREVIOUSLY REMOVED", ignore_case = TRUE)) &
          str_detect(final_charge, regex("AGGRAVATED FELONY", ignore_case = TRUE)) ~ "Prior removal + agg. felony",
        str_detect(final_charge, regex("PREVIOUSLY (ORDERED )?REMOVED", ignore_case = TRUE)) ~ "Prior removal, no agg. felony",
        str_detect(final_charge, regex("^AGGRAVATED FELONY", ignore_case = TRUE)) ~ "Aggravated felony",
        str_detect(final_charge, regex("CONTROLLED SUBSTANCE|DRUG|MORAL TURPITUDE", ignore_case = TRUE)) ~ "Other criminal grounds",
        final_charge %in% c("ALIEN PRESENT WITHOUT ADMISSION OR PAROLE - (PWAs)",
                            "IMMIGRANT WITHOUT AN IMMIGRANT VISA") ~ "No admission / no visa",
        final_charge %in% c("NONIMMIGRANT OVERSTAY",
                            "FAILURE TO ATTEND REMOVAL PROCEEDING") ~ "Overstay / missed hearing",
        .default = "Other"
      ),
      charge_group = fct_infreq(charge_group)   # largest group becomes the reference level
    )
}

log_step("Recoding and missingness")
stays <- add_charge_group(stays)
stays |> count(charge_group, sort = TRUE)
# check what landed in "Other" and add rules for anything large
stays |> filter(charge_group == "Other") |> count(final_charge, sort = TRUE)
if (mean(stays$charge_group == "Other") > max_other_share) warning("Large 'Other' group in charge_group")
