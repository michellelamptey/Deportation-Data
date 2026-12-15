# findings.R
# summary numbers cited in the findings and substantive takeaways. 
# this must be run after circular_transfers_processing.Rmd, as it uses objects created by that workflow

# ---- setup -------------------------------------
library(tidyverse)

needed <- c("stays", "train", "valid", "test", "train_impute", "x_imp", "fit_imp",
            "keep_facilities", "hub_share_changed", "hub_choice", "hold_hub_pattern",
            "days_to_return", "direct_check", "label_counts", "min_follow_up",
            "report", "window", "dev_mode", "auc_imp_test", "auc_imp_valid_all",
            "auc_imp_valid_same", "auc_cc_valid", "num_cols")
missing_objs <- needed[!map_lgl(needed, exists)]
if (length(missing_objs)) stop("Knit the processing Rmd first. Missing: ",
                               paste(missing_objs, collapse = ", "))
if (dev_mode)        warning("dev_mode = TRUE: these numbers come from the 5,000-stay sample")
if (window != "long") warning("Findings are meant to come from the long-window run")

# ---- prices published on ICE website  -------------------------------------

BED_RATE        <- 220     # ICE FY2026 cost per bed-day
LEG_CHARTER     <- 630     # Reuters: per person, fully loaded ICE charter
LEG_HALF_LOAD   <- 1260    # FT $8,577/flight-hour at ~50% load
REMOVAL_FLIGHT  <- 2500    # per-person removal flight
ICE_STATED_COST <- 18100   # ICE's per-deportation figure
ICE_ALOS        <- 52      # ICE FY2026 average length of stay
fmt <- \(x, d = 0) format(round(x, d), big.mark = ",", nsmall = d)

# ---- sample  -------------------------------------
report$row_log                                       # stays/stints after each cleaning step
# step               n_stays n_stints
# <chr>                <int>    <int>
#   1 loaded             1264756  3202317
# 2 time window (long) 1197620  3046583
# 3 dedupe stints      1197620  3002070
# 4 cleaned            1197620  3002070
sample_summary <- tibble(
  stays_after_cleaning    = nrow(stays),             # after the follow-up cutoff
  people                  = n_distinct(stays$unique_identifier),
  first_facilities        = n_distinct(stays$detention_facility_code_first),
  facilities_after_lump   = length(keep_facilities), # + 1 "Other facility" level
  follow_up_cutoff_days   = as.numeric(min_follow_up, "days"),
  extract_date            = report$extract_date)
sample_summary
# stays_after_cleaning people first_facilities facilities_after_lump follow_up_cutoff_days extract_date
# <int>  <int>            <int>                 <int>                 <dbl> <date>      
#   1              1058039 988233              648                   396                   151 2026-08-06  

# ---- automated decisions  -------------------------------------

# hub rule (decided on short-window stays): share of stays whose label changes
c(hub_share_changed = round(hub_share_changed, 4), hub_choice = hub_choice)
# hub_choice == "nohub" means hold rooms / hubs were REMOVED from the sequence
# hub_share_changed        hub_choice 
# "0.0649"           "nohub" 

# stints-built sequence vs. the facility string in the stays file
# stays |> count(circular_naive, circular_naive_string)
# circular_naive circular_naive_string      n
# <lgl>          <lgl>                  <int>
#   1 FALSE          FALSE                 980887
# 2 TRUE           TRUE                   77152
c(n_disagree     = sum(stays$circular_naive != stays$circular_naive_string),
  share_disagree = round(mean(stays$circular_naive != stays$circular_naive_string), 4))
# n_disagree share_disagree 
# 0              0 

# stays where stints share a book-in time (order uncertain)
count(stays, tied_book_ins)
# tied_book_ins       n
# <lgl>           <int>
#   1 FALSE         1058038
# 2 TRUE                1

# direct returns should all be circular (hubs counted, like the SQL)
c(direct_return_but_not_circular =
    sum(direct_check$any_direct_return & !direct_check$circular_naive))
# direct_return_but_not_circular 
# 0 

# time from book-in to first return (short-window circular stays)
summary(days_to_return$d)
# Min.  1st Qu.   Median     Mean  3rd Qu.     Max. 
# 0.1611  18.0670  39.2458  63.1325  82.1365 554.0722 

nrow(days_to_return)
#[1] 25095

# ---- base rates  -------------------------------------
tibble(set           = c("all stays", "train", "validation", "test"),
       n             = c(nrow(stays), nrow(train), nrow(valid), nrow(test)),
       circular_rate = round(c(mean(stays$circular_transfer), mean(train$circular_transfer),
                               mean(valid$circular_transfer), mean(test$circular_transfer)), 3))

# set              n circular_rate
# <chr>        <int>         <dbl>
#   1 all stays  1058039         0.037
# 2 train       866528         0.036
# 3 validation   60930         0.038
# 4 test        130581         0.038

# direct returns: unit is an ARRIVAL, in contrast to earlier (a stay / person)
label_counts |>
  mutate(direct_return_rate = round(positives / resolved, 4))   # denominator = resolved arrivals

# arrivals resolved positives direct_return_rate
# 1  1748915  1683744    103802             0.0616

# the same thing at the stay level (comparable with the circular rate)
c(stays_with_direct_return = sum(direct_check$any_direct_return),
  share_of_stays           = round(mean(direct_check$any_direct_return), 4))
# stays_with_direct_return           share_of_stays 
# 79907.0000                   0.0667 

# ---- missing data  -------------------------------------
# imputation check (training data)
imputed_num <- num_cols[map_lgl(num_cols, \(x) anyNA(train[[x]]))]
imputation_check <- map(imputed_num, \(x) tibble(
  variable      = x,
  pct_missing   = mean(is.na(train[[x]])),
  observed_mean = mean(train[[x]], na.rm = TRUE),
  imputed_mean  = mean(train_impute[[x]]),
  observed_sd   = sd(train[[x]], na.rm = TRUE),
  imputed_sd    = sd(train_impute[[x]]))) |>
  list_rbind() |>
  arrange(desc(pct_missing))
imputation_check
# variable         pct_missing observed_mean imputed_mean observed_sd imputed_sd
# <chr>                  <dbl>         <dbl>        <dbl>       <dbl>      <dbl>
#   1 days_since_entry       0.279          646.         467.       1916.      1652.

# imputed vs complete case (validation) and the final test AUC
tibble(model = c("complete case (complete validation rows)",
                 "imputed (same complete validation rows)",
                 "imputed (all validation rows)",
                 "imputed, TEST set"),
       auc   = round(c(auc_cc_valid, auc_imp_valid_same, auc_imp_valid_all, auc_imp_test), 3))
# model                                      auc
# <chr>                                    <dbl>
#   1 complete case (complete validation rows) 0.745
# 2 imputed (same complete validation rows)  0.762
# 3 imputed (all validation rows)            0.74 
# 4 imputed, TEST set                        0.719

# penalized logistic regression
coefs <- as.matrix(coef(fit_imp, s = "lambda.1se"))
coef_table <- tibble(term = rownames(coefs), estimate = coefs[, 1]) |>
  filter(term != "(Intercept)", estimate != 0) |>
  mutate(odds_ratio = exp(estimate)) |>
  arrange(desc(abs(estimate)))

c(n_predictors = ncol(x_imp$train),
  lambda_1se   = signif(fit_imp$lambda.1se, 3),
  n_nonzero    = nrow(coef_table))                   # excludes the intercept
# n_predictors   lambda_1se    n_nonzero 
# 1.915e+03    2.770e-04    5.710e+02 
coef_table |> slice_head(n = 15)                     # largest effects, either sign
# coefficients are per unit of each predictor
# asof_rate runs 0-1, so you have to divide by 100 for per-point
# term                                           estimate odds_ratio
# <chr>                                             <dbl>      <dbl>
#   1 religionCatholicD7AW88JW4                          6.59      731. 
# 2 religionChistian/ Catholic                         5.33      206. 
# 3 religionsENTERIO                                   4.33       76.2
# 4 religionSihk                                       4.23       68.5
# 5 msc_chargeRiot - Interfere Firearm                 4.12       61.8
# 6 religionChristian Ordtodox                         4.05       57.4
# 7 religionEritrean Orthodox                          4.01       55.3
# 8 religionEritrean Orthodx                           3.97       52.9
# 9 religionGeorgia Orthodox                           3.88       48.5
# 10 religionShia Islam                                 3.80       44.7
# 11 religionMUISLIM                                    3.74       42.0
# 12 religionMEDELLIN                                   3.39       29.5
# 13 final_charge** NONIMMIGRANT WITHOUT VALID VISA     3.33       28.0
# 14 final_chargeFamily Benefit from Trafficking        3.21       24.7
# 15 religionBuddhist & Catholic                        3.20       24.6


# ---- 1 year of wasted government dollars -------------------------------------
# findings: calculating wasted government dollars for these direct and circular transfers

cost_end   <- max(as_date(stays$stay_book_in_date_time))
cost_start <- cost_end - years(1)

seq_used <- if (hub_choice == "naive") "facility_seq" else "facility_seq_nohub"

cost_stays <- stays |>
  filter(between(as_date(stay_book_in_date_time), cost_start, cost_end)) |>
  left_join(select(direct_check, stay_ID, any_direct_return), by = "stay_ID") |>
  mutate(
    any_direct_return = coalesce(any_direct_return, FALSE),
    stay_days  = as.numeric(difftime(stay_book_out_date_time, stay_book_in_date_time, units = "days")),
    completed  = !is.na(stay_days),
    visits     = map_int(.data[[seq_used]], \(v) length(rle(v)$values)),
    transfers  = pmax(visits - 1L, 0L),
    revisits   = visits - map_int(.data[[seq_used]], n_distinct),   # redundant repeat visits
    group = case_when(circular_transfer ~ "circular",
                      ever_transferred  ~ "transferred, not circular",
                      .default          = "never transferred"))

c(window = paste(cost_start, "to", cost_end),
  stays  = nrow(cost_stays),
  share_still_open = round(mean(!cost_stays$completed), 4))  # excluded from mean stay length
# window                      stays           share_still_open 
# "2025-03-08 to 2026-03-08"                   "398536"                   "0.0324" 

# direct returns are a SUBSET of circular stays, not a separate group
cost_stays |> count(circular_transfer, any_direct_return)
# circular_transfer any_direct_return      n
# <lgl>             <lgl>              <int>
#   1 FALSE             FALSE             356168
# 2 FALSE             TRUE               24427
# 3 TRUE              FALSE               3165
# 4 TRUE              TRUE               14776

# group profile (completed stays for days; all stays for counts)
group_profile <- cost_stays |>
  group_by(group) |>
  summarise(n              = n(),
            mean_days      = mean(stay_days, na.rm = TRUE),
            median_days    = median(stay_days, na.rm = TRUE),
            mean_stints    = mean(n_stints),
            mean_transfers = mean(transfers),
            mean_revisits  = mean(revisits),
            .groups = "drop") |>
  mutate(share = n / sum(n),
         bed_cost       = mean_days * BED_RATE,
         transport_cost = mean_transfers * LEG_CHARTER,
         total_cost     = bed_cost + transport_cost)
group_profile
# group         n mean_days median_days mean_stints mean_transfers mean_revisits  share bed_cost transport_cost total_cost
# <chr>     <int>     <dbl>       <dbl>       <dbl>          <dbl>         <dbl>  <dbl>    <dbl>          <dbl>      <dbl>
#   1 circular  17941      89.5       64.1         6.35           4.03          1.30 0.0450   19694.          2536.     22231.
# 2 never t…  68856      18.6        2.03        1.02           0             0    0.173     4098.             0       4098.
# 3 transfe… 311739      46.9       28.9         3.33           1.24          0    0.782    10320.           780.     11100.



# making it pretty
saveRDS(group_profile, "group_profile.rds")
# while you're at it, save anything else you might cite or plot later:
saveRDS(list(group_profile = group_profile, coef_table = coef_table,
             cost_stays = cost_stays, sample_summary = sample_summary),
        "findings_objects.rds")



# direct-return breakdown inside the circular group
cost_stays |>
  filter(circular_transfer) |>
  group_by(any_direct_return) |>
  summarise(n = n(), mean_days = mean(stay_days, na.rm = TRUE),
            mean_transfers = mean(transfers), .groups = "drop")
# any_direct_return     n mean_days mean_transfers
# <lgl>             <int>     <dbl>          <dbl>
#   1 FALSE              3165     108.            4.97
# 2 TRUE              14776      85.9           3.82


# ---- excess cost of circular stays -------------------------------------------

# Excess = circular mean minus a comparison group's mean, for days and for transfer legs.
#   comparison "all non-circular":         upper bound (includes never-transferred, short stays)
#   comparison "transferred, not circular": more like-for-like

##############################################################################
#### WHY NOT HAVE AN COLUMN FOR CIRCULAR + NO TRANSFERS THO? #################
##############################################################################

# Compares circular stays to two groups: 
# all non-circular stays (upper bound) 
# transferred-but-not-circular stays (closer like-for-like)
# under three scenarios: 
# bed-per-diem only
# bed-per-diem + $630 per flight
# bed-per-diem + $1,260 per flight

circ <- filter(group_profile, group == "circular")

comparisons <- list(
  "all non-circular" = cost_stays |> filter(!circular_transfer),
  "transferred, not circular" = cost_stays |> filter(group == "transferred, not circular"))

excess <- imap(comparisons, \(df, nm) {
  extra_days <- circ$mean_days      - mean(df$stay_days, na.rm = TRUE)
  extra_legs <- circ$mean_transfers - mean(df$transfers)
  tibble(comparison = nm,
         extra_days = extra_days,
         extra_legs = extra_legs,
         scenario   = c("low: bed-days only", "medium: + $630 legs", "high: + $1,260 legs"),
         leg_cost   = c(0, LEG_CHARTER, LEG_HALF_LOAD))
}) |>
  list_rbind() |>
  mutate(per_stay = extra_days * BED_RATE + extra_legs * leg_cost,
         total    = per_stay * circ$n)

# floor: your original calculation (same stay length, + 2 charter legs) = transport only
transport_floor <- circ$n * 2 * LEG_CHARTER

excess |> mutate(across(c(extra_days, extra_legs), \(x) round(x, 1)),
                 across(c(per_stay, total), fmt))

# comparison                extra_days extra_legs scenario            leg_cost per_stay total      
# <chr>                          <dbl>      <dbl> <chr>                  <dbl> <chr>    <chr>      
#   1 all non-circular                47.8        3   low: bed-days only         0 "10,512" 188,600,375
# 2 all non-circular                47.8        3   medium: + $630 legs      630 "12,410" 222,646,424
# 3 all non-circular                47.8        3   high: + $1,260 legs     1260 "14,308" 256,692,472

# 4 transferred, not circular       42.6        2.8 low: bed-days only         0 " 9,374" 168,181,931
# 5 transferred, not circular       42.6        2.8 medium: + $630 legs      630 "11,131" 199,697,399
# 6 transferred, not circular       42.6        2.8 high: + $1,260 legs     1260 "12,887" 231,212,868

c(transport_only_floor = fmt(transport_floor))
# transport_only_floor 
# "22,605,660" 

# ---- per-stay cost: reality vs. a world without circular transfers -----------
# Circular transfer world: n circular transfers (average stay length for circular transfers * daily bed rate + I(has_circular_transfer) * 2 * unit transfer cost) + n non-circular transfers (average stay length for non-circular transfers * daily bed rate)
# Counterfactual: circular stays get like-for-like comparison group's days and transfers.

# removal flight applied to everyone, assuming that ICE's calculation is done assuming the end result is deportation. 
like <- filter(excess, comparison == "transferred, not circular", scenario == "medium: + $630 legs")
completed_stays <- filter(cost_stays, completed)

per_stay_reality <- mean(completed_stays$stay_days * BED_RATE +
                           completed_stays$transfers * LEG_CHARTER)
per_stay_counterfactual <- per_stay_reality - mean(completed_stays$circular_transfer) * like$per_stay

benchmarks <- tibble(
  figure = c("ICE stated cost per deportation",
             "ICE bottom-up (ALOS x bed rate + removal flight)",
             "This study: bed + transport + removal flight",
             "This study, without circular transfers"),
  cost   = c(ICE_STATED_COST,
             ICE_ALOS * BED_RATE + REMOVAL_FLIGHT,
             per_stay_reality + REMOVAL_FLIGHT,
             per_stay_counterfactual + REMOVAL_FLIGHT))
benchmarks |> mutate(cost = fmt(cost))

# figure                                           cost  
# <chr>                                            <chr> 
#   1 ICE stated cost per deportation                  18,100
# 2 ICE bottom-up (ALOS x bed rate + removal flight) 13,940
# 3 This study: bed + transport + removal flight     12,847
# 4 This study, without circular transfers           12,370

###############################################################################
######## HOW THE HECK IS THIS SMALLER THAN THEIR ESTIMATE ????? ###############
###############################################################################

# ---- opportunity cost: what the money spent on transfers could have paid for instead

waste_for_tradeoffs <- like$total   # like-for-like comparison, medium scenario; change if needed

# copied directly from the EPI calculator excel sheet
tradeoffs <- tribble(
  ~item,                     ~cost_npp_2025, ~cost_epi_2026,
  "Teachers",                 94048,          112110,
  "Firefighters",             82773,           99799,
  "People on Medicaid",        8567,            8708,
  "Veterans' medical care",   18319,           20665,
  "Head Start slots",         17187,           15535,
  "Registered nurses",       133673,          145707,
  "SNAP benefits",             2271,            2274,
  "Paid parental leave",      16705,           16772,
  "Public housing units",      8755,           10700) |>
  mutate(could_fund_epi = floor(waste_for_tradeoffs / cost_epi_2026),
         could_fund_npp = floor(waste_for_tradeoffs / cost_npp_2025))

c(excess_cost_used = fmt(waste_for_tradeoffs))
# excess_cost_used 
# "199,697,399" 
tradeoffs
# item                   cost_npp_2025 cost_epi_2026 could_fund_epi could_fund_npp
# <chr>                          <dbl>         <dbl>          <dbl>          <dbl>
#   1 Teachers                       94048        112110           1781           2123
# 2 Firefighters                   82773         99799           2000           2412
# 3 People on Medicaid              8567          8708          22932          23310
# 4 Veterans' medical care         18319         20665           9663          10901
# 5 Head Start slots               17187         15535          12854          11619
# 6 Registered nurses             133673        145707           1370           1493
# 7 SNAP benefits                   2271          2274          87817          87933
# 8 Paid parental leave            16705         16772          11906          11954
# 9 Public housing units            8755         10700          18663          22809


# Assumptions and Totals	
# Mass deportation (total cost) ($000)	$268,999,966 
# Projected inflation 2027	2.5%
# Projected inflation 2028	2.4%
# Total income tax after credits, USA ($000) (2022)	$2,111,800,065
# Number of returns owing income tax after credits (2022)	114,064,762
waste_for_tradeoffs / 114064762
tradeoffs$could_fund_npp
