# RESEARCH QUESTION 1: WHAT PREDICTS CIRCULAR TRANSFERS?
# dataset: detention_stays
# Predictors: age_at_stay_book_in_approximate, gender, citizenship_country, book_in_criminality, conviction, final_program, apprehension_final_program_group, state_first, core_based_statistical_area_type_first 
# Outcome label: 
#                 circular_transfer: binary 
#                                          (1 if the same value is in transfer_to and transfer_from; 
#                                          (0 else)

# note: stint is a single stint at a single facility
# stay is the full detention in ice custody from initial book-in to final deportation

######################################
###### STEP 1: DATA UPLOAD ###########
######################################

# load packages
library(readxl)
library(tidyverse)
library(skimr)

# load small versions of the datasets to make them quickly workable

######## dataset 1: detention_stays ##########
detention_stays <- readxl::read_xlsx(
  path = '/Users/darialocher/Library/CloudStorage/GoogleDrive-darlocher@gmail.com/.shortcut-targets-by-id/1p4eptok6uc56oAHLiLBQvD-cMEY7fuMn/Fall 2026/Messy Data & Machine Learning/Messy Data Final Project - Fall 2026/Data/detention-stays-latest.xlsx',
  sheet = 1,
  range = "A1:BY80000",
  col_names = TRUE,
  col_types = c("skip", "numeric", "text", "numeric", "numeric", "numeric", "text", "text", "text", "numeric", "text", "date", "text", "date", "text", "text", "text", "text", "date", "text", "text", "text", "numeric", "text", "text", "text", "date", "date", "text", "text", "skip", "numeric", "numeric", "numeric", "logical", "text", "text", "text", "text", "text", "numeric", "text", "skip", "date", "date", "text", "skip", "date", "date", "text", "skip", "date", "date", "text", "text", "text", "text", "skip", "text", "text", "numeric", "text", "text", "text", "text", "skip", "text", "text", "skip", "text", "text", "text", "text", "skip", "text", "text", "numeric"),
  guess_max = 1000)

dplyr::glimpse(detention_stays)

detention_stays |> skimr::skim_without_charts()

######## dataset 2: detention_stints ##########
detention_stints <- readxl::read_xlsx(
  path = '/Users/darialocher/Library/CloudStorage/GoogleDrive-darlocher@gmail.com/.shortcut-targets-by-id/1p4eptok6uc56oAHLiLBQvD-cMEY7fuMn/Fall 2026/Messy Data & Machine Learning/Messy Data Final Project - Fall 2026/Data/detention-stints-latest.xlsx',
  sheet = 1,
  range = "A1:BG80000",
  col_names = TRUE,
  col_types = c("numeric", "numeric", "numeric", "text", "date", "text", "text", "numeric", "text", "date", "text", "date", "text", "text", "text", "date", "text", "text", "text", "text", "date", "text", "text", "text", "numeric", "text", "text", "text", "date", "date", "text", "text", "skip", "skip", "numeric", "numeric", "skip", "skip", "skip", "skip", "numeric", "numeric", "logical", "text", "text", "text", "numeric", "text", "logical", "logical", "logical", "text", "text", "text", "text", "numeric", "text", "text", "numeric"),
  # for some reason it sees 77 columns even though there are only 59 so i skipped the last 18
  guess_max = 1000)

dplyr::glimpse(detention_stints)

detention_stints |> skimr::skim_without_charts()


# note: "There were 50 or more warnings (use warnings() to see the first 50)"
# because the data in the excel document wasn't coded with the right data type

# note: the amount of data was too much. we had to use a sql dataset because it was unwieldy in excel and too large for csv, and only john's computer was fast enough to do this. 


######################################
###### STEP 2: DATA CLEANUP ##########
######################################

# Remove irrelevant years
filter(mdy > 1/6/2024) # remove data from before trump's 2nd inauguration

# Remove duplicates
# aka all rows that the researchers believe are likely duplicates (duplicate_drop_row, duplicate_likely, duplicate_likely_sameday)
filter(duplicate_drop_row != TRUE)
filter(duplicate_likely != TRUE)
filter(duplicate_likely_sameday != TRUE)

# Remove irrelevant columns
# id / data cleaning columns
core_based_statistical_area
core_based_statistical_area_type
core_based_statistical_area_code
duplicate_drop_row
duplicate_likely
duplicate_likely_sameday

# chronologically later variables (e.g. related to release)
release_within_60_days
release_within_90_days
stay_release_reason
stay_release_reason_simple
departed_date
departure_country
stay_book_out_date_time
stay_length_days 
stint_length_days # the full stay: stay_book_out_date_time - stay_book_in_date_time

# do we remove entries from rows that have dates after the transfer? e.g. see a judge after a transfer
# create new variable: if they saw a judge before transfer
already_seen_a_judge <- ifelse(court_date < transfer_date, TRUE, FALSE)
ever_sees_a_judge <- ifelse(court_date != "", TRUE, FALSE)
# interesting to see if there is a relevant number of people who saw a judge later, because maybe they transferred in order to see the judge. but this should be a internal exloratory analysis -- we can't publish this because this is chronologically invalid

# count number of days before a transfer that they saw a judge & remove rows where they see a judge after
number_of_days_before_transfer_they_Saw_A_judge <- court_date - transfer_date
number_of_days_before_transfer_they_Saw_A_judge <- ifelse(transfer_date < court_date, NA, number_of_days_before_transfer_they_Saw_A_judge)

# similar to stay_length_days but the length of a stay before a transfer 
stay_length_before_transfer <- transfer_date - stay_book_in_date_time

# deal with impossible values (that seem like data entry errors)
# option 1: listwise delete impossible rows 
# option 2: drop problematic variables
# e.g. age_stay != age_stint != birth_year
#$ age_at_stint_book_in_approximate              <dbl> 40
#$ age_at_stay_book_in_approximate               <dbl> 25
#$ birth_year                                    <dbl> 1986
# option 3: fix the problematic values through chained ifelse statements (case when or while loop)
# if two of the three age variables agree, override the third
# if all differ, set them all to agree with birth_year (since age is approx. and birth year isn't)

# clean up data types
# code factors as factors
# code all missing data as NA (actual missingness) rather than "NA" or "", etc.
# check that missing data isn't coded as "missing" or "0"


# Deal with missing data
# drop or impute the missing values:
# one option: Multiple Imputation via MICE for high-missingness risk fields like case_threat_level and felon
# second option: drop listwise



######################################
###### STEP 3: DATA PROCESSING #######
######################################
# create the outcome label circular_transfer: 1 if there are duplicate facility names

detention_facility_codes_all

head(detention_stays$detention_facility_codes_all)

##### THIS IS AN EXAMPLE OF AN OBSERVATION WITH CIRCULAR TRANSFERS!
glimpse(detention_stays[6,])
detention_stays <- detention_stays |> 
  mutate(circular_transferred <- ifelse("two facilities names in the list are the same")
         )

# OPTION 1: split_fac_codes <- unlist(strsplit(tolower(detention_facility_codes_all), "\\W+"))
"MIAHOLD; FLDSSFS; KRO; KRHUBFL; KRO; KRHUBFL"

"MIAHOLD; 
FLDSSFS; 
KRO; 
KRHUBFL; 
KRO; 
KRHUBFL"
# if there's more than one duplicate, flag as TRUE
# unique(words[duplicated(split_fac_codes)])

# OPTION 2: map and str_extract_all
df |>
mutate(
  facilities = str_extract_all(tolower(detention_facility_codes_all), "\\b\\w+\\b"),
  dups = map(facilities, ~ unique(.x[duplicated(.x)]))
)
circular_transferred <- ifelse(dups != "", TRUE)
# OPTION 3: qdap::duplicates()
# https://www.rdocumentation.org/packages/qdap/versions/2.4.6.1/topics/duplicates
circular_transferred <- duplicates(detention_facility_codes_all, threshold = 1)

############################################
###### STEP 4: RUN A ML ALGORITHM ##########
############################################

# with circular_transferred as the outcome variable



###################################################
###### STEP 5: EVALUATE THE ML ALGORITHM ##########
###################################################

# ROC curve?
