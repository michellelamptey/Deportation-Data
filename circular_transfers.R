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

# note: this code is copied over from assignment3B.R

clean_sqf <- function(data = sqf_data){
  if(isFALSE(tibble::is_tibble(data))){
    stop("data should be a tibble")
  }
  # input: tibble
  # output: tibble cleaned
  # removes irrelevant columns
  # removes incomplete rows
  # converts categorical variables into factors
  
  # restrict the data to only relevant columns
  data_cleaned <- data |> filter(suspected.crime == "cpw") |>
    select(starts_with("additional.") | 
           starts_with("stopped.bc.") |
           "day", "month", "year", "time.period"
    )
  
  # restrict to complete cases, so no row has any missing information
  data_cleaned <- data_cleaned[rowSums(is.na(data_cleaned))==0,]
  
  # convert categorical variables (n values < 10) into factor variables
  data_cleaned <- data_cleaned |> 
    mutate(
      time.period = as.factor(time.period),
      precinct = as.factor(precinct)
  )
  # return the cleaned tibble
  return(data_cleaned)
}


train_logistic <- function(data = sqf_cleaned){
  if(isFALSE(tibble::is_tibble(data))){
    stop("data should be a tibble")
  }
  # input: tibble (cleaned)
  # output: the named vector of coefficients as coefficients
  
  # Trains a logistic regression model on all of the stops in 2008, where the outcome variable is whether or not a weapon is found and the predictor variables are everything else, except the year variable
  # QUESTION: for circular transfers this would...? train a logistic reg model on all detainees in 2024, where the outcome variable is whether or not there was a circular transfer and the predictor variables are everything else (except the circular transfer variables & all variables that came after it chronologically)
  
  # note that i took out the male / female binary here from the original assignment
  
  library(ROCR)
  
  data_cleaned_for_model <- data |> filter(year == "2008") |> select(!year)
  
  model_1 <- glm(found.weapon ~ ., data = data_cleaned_for_model, 
                 family = binomial(link = "logit"))
  coefficients <- coefficients(model_1)
  
  # using the logistic regression model, create a vector named predict_male with a single element, the probability of the following person carrying a weapon: 
  
  # create a new row containing the variable values for the observation that you want to predict
  # QUESTION: do we need to add info (demographics, etc.) like in assignment3B.R? or only variables that we think are relevant (i.e. through model selection?)
  test_data <- data_cleaned_for_model[0,] |> add_row(
    "additional.investigation" = FALSE,
    "month" = "October", # - 10/4/2008
    "time.period" = "6" # - 8pm 
  )
  # predict the value of circular_transfers for this individual
  predicted_obs <- predict(model_1, newdata = test_data, type = "response")
  
  # create a vector named test_predictions with a vector of predicted probabilities, using the logistic model to generate the predicted probabilities of weapon recovery for all stops made in 2009. 
  # QUESTION: what is the equivalent? pred. probs of circular transfers for all detainees in 2024?
  data_2024 <- data |> filter(year == "2024") |> select(!year)
  test_predictions <- predict(model_1, newdata = data_2024, type = "response")
  
  # create a vector named auc with a single element, the computed AUC of the model for all stops made in 2009, using the ROCR package
  auc_2024 <- performance(
    prediction.obj = prediction(predictions = test_predictions, labels = data_2024$circular_transfers),
    measure = "auc")@y.values[[1]]
  
  # return a named list with the following elements:
  return(list(
    coefficients = coefficients,
    predicted_obs = predicted_obs,
    test_predictions = test_predictions,
    auc = auc_2024
  )
  )
}

#install.packages("ROCR")
library(tidyverse)
library(ROCR)
# read the data
detention_stays <- readr::read_csv('data/detention_stays.csv')
# Process the data
stays_cleaned <- clean_sqf(data = detention_stays)
# predict circular transfers
output <- train_logistic(data = stays_cleaned)
coefficients <- output[['coefficients']]
predicted_obs <- output[['predicted_obs']]
test_predictions <- output[['test_predictions']]
auc <- output[['auc']]

##############################################################
#################### NEURAL NETWORK MODEL ####################
############ ALTERNATIVE TO LOGISTIC REGRESSION ##############
##############################################################
# copied from assignment_3_questionB4.R

library(tidyverse)
library(torch)
library(coro)

# STEP 1: Select a set of predictor variables
# Feel free to generate new features, e.g., interaction terms, but be sure to only use variables that are determined before the outcome would have been known (e.g., don't use n_stints to predict whether or not someone was transferred).

clean_dataset_for_nn <- function(data = data){
  # input: dataset
  # output: dataset cleaned
  # prepares dataset for neural network analysis
  # engineers outcome var
  # drops irrelevant columns
  # makes dummy variables for factor variables
  
  if(isFALSE(tibble::is_tibble(data))){
    stop("data should be a tibble")
  }
  # create circular_transfer variable & drop irrelevant columns
  data_cleaned <- data |> 
    mutate(circular_transferred = if_else("duplicate facility name in facility_codes")) |>
    select( # all relevant variables (covariates and outcome variable)
      #starts_with("additional.") | 
      #starts_with("force.") | 
      "circular_transferred","time.period", "year", "officer.uniform", 
    )
  
  # Make dummy variables for factor variables
  dummy_vars <- c("year", "subject.race", "subject.hispanic", "subject.sex", "location.housing")
  data_cleaned <- data_cleaned |> 
    filter(if_all(everything(), ~ !is.na(.x))) |> # drop incomplete observations
    mutate(across(all_of(dummy_vars), ~ factor(.x))) # make numeric
  
  dummies <- model.matrix( # expands factors to a set of dummy variables 
    ~ year + subject.race + subject.hispanic + subject.sex + location.housing, # vars
    data = data_cleaned # dataset
  )[, -1] # drop attr(,"assign")
  
  # swap the original categorical columns for the dummy columns
  data_cleaned <- data_cleaned |>
    select(-all_of(dummy_vars)) |> # drop original cols 
    bind_cols(as_tibble(dummies)) # descriptive colnames
  
  # return this cleaned tibble
  return(data_cleaned)
}
# clean the data
clean_data <- raw_data |> clean_dataset()

# STEP 2: Create a train-test split of the data 
# either randomly (e.g., train on a random 50% of rows and test on the other half) 
# or temporally (e.g. 2008-2010 data for training and 2011 for testing)

# make train data from first two years (2009, 2010) & scale continuous data
# QUESTION: scale continuous data separately on train and test? or scale both to train?
train_data <- clean_data |> 
  filter(year2009 == 1 | year2010 == 1) |> 
  select(-year2011, -year2012, -year2013, -year2014, -year2015, -year2016) |>
  # Scaling the continuous data
  mutate(across(c(time.period, 
                  subject.age, subject.height, 
                  subject.weight), ~ as.numeric(scale(.x))))

# make test data from next year (2011) & scale continuous data
test_data <- clean_data_3b4 |> 
  filter(year2011 == 1)|> 
  select(-year2011, -year2012, -year2013, -year2014, -year2015, -year2016)  |>
  # Scaling the continuous data
  mutate(across(c(time.period, 
                  subject.age, subject.height, 
                  subject.weight), ~ as.numeric(scale(.x))))

# STEP 4: 
# Fit a neural network model on the training data
# Use it to make predictions for the test data

torch_dataset <- torch::dataset(
  # Define the outcome (y) and covariates (x matrix) in every batch 
  initialize = function(input_set) {
    
    self$x <- torch::torch_tensor(
      as.matrix(input_set |> select(-circular_transfers)), dtype = torch_float())
    self$y <-  torch::torch_tensor(
      as.matrix(input_set |> select(circular_transfers)), dtype = torch_float())
  },
  # Defines the form of the data, for when we want to access it
  .getitem = function(i) {
    list(x = self$x[i, ], y = self$y[i]$unsqueeze(1))
  },
  .length = function() {
    self$x$size(1)
  }
)

# Now we will make our instances of the datasets, for the train and test groups
torch_train <- torch_dataset(input_set = train_data)
torch_test <- torch_dataset(input_set = test_data)

# We simple pass our train dataset to the dataloader, with a specific batch size
torch_train_dl <- torch::dataloader(torch_train, batch_size = 512) # 512 instead of 50 ?
# Looking at how many batches we will have!
torch_train_dl$.length()

# Dimension of our input 
nn1 <- nn_sequential( 
  nn_linear(ncol(train_3b4) - 1, 6), # We need 36 nodes to start! One for each covariate
  nn_relu(), # Add in an activation function
  nn_linear(6, 1), # The next linear layer 
  nn_sigmoid()
)

# Number of times ALL the data passes through the nn 
nEpochs <- 5

# Function to calculate binary cross entropy loss
criterion <- nn_bce_loss() 

# Algorithm for updating the weights 
optimizer <- optim_adam(nn1$parameters, lr = 0.0001) 

# keep track of the calculated losses 
losses <- c()
idx <- 1

###### training loop ######
# Number of times we loop through all of batches
for (i in 1:nEpochs) {
  
  # Iterate over all the batches in the dataset 
  coro::loop(for (batch in torch_train_dl) {
    # Reset the gradients of all parameters (i.e. get rid of last loop's gradients)
    optimizer$zero_grad()
    # Create probabilities for the current batch 
    preds <- nn1(batch$x)
    # Compute the loss by comparing to binary outcomes 
    loss <- criterion(preds, batch$y)
    # Compute the gradients by looking at the loss function
    loss$backward()
    # Update the weights based on the gradients
    optimizer$step()
    # add to our Loss vector
    losses[idx] <- as.numeric(loss$detach())
    idx <- idx + 1
  })
}

# peek at our loss over training by plot:
df <- data.frame(
  index = 1:length(losses), losses
)

# 2. Plot using geom_line() to see how it does at each batch
ggplot(df, aes(x = index, y = losses)) +
  geom_line() + 
  geom_smooth(method = "loess", color ="red")

# after training is complete, check how well it performs on our held out test set. To do this we have to first put it into evaluation mode - which freezes the weights.
nn1$eval()

test_probs <- as_array(nn1(torch_test$x))
test_y <- as_array(torch_test$y)

###################################################
###### STEP 5: EVALUATE THE ML ALGORITHM ##########
###################################################

# ROC curve?

# copied from assignment_3_questionB4.R
# use a threshold of 0.5 and see how many are correct
test_preds <- ifelse(test_probs >= 0.5, 1, 0)

# recall-at-k% plot
# sweep over all possible thresholds. for each given threshold: 
# - the x value represents the proportion of observations with estimated probability above the threshold
# - the y-value represents the corresponding recall. 

data_recall_at_k <- data.frame(
  id = 1:nrow(test_y),
  pred_prob = test_probs,
  actual_y = test_y
)

# Sort data by prediction descending
data_sorted <- data_recall_at_k |> arrange(desc(pred_prob))

# Compute cumulative recall at every index position
data_sorted <- data_sorted |>
  mutate(
    prob_circular_transfer = row_number()/n(), # rank / total
    recall_at_k = cumsum(actual_y == 1) / sum(actual_y == 1)
  )

# View recall up to the 10th item
head(data_sorted[, c("prob_circular_transfer", "actual_y", "recall_at_k")], 10)

ggplot(data = data_sorted) +
  geom_point(aes(x = prob_force, y = recall_at_k), size = 0.25) +
  labs(title = "Recall-at-k% plot",
       subtitle= "ICE deportation data looking at circular transfers",
       y = "Percent of circular transfers", 
       x = "Percent of observations") +
  coord_cartesian(xlim = c(0,1), ylim = c(0,1)) +
  theme_minimal()


# Note: sweeping over all thresholds is equivalent in practice to: 
# 1) ranking stops in descending order by estimated probability
data_sorted$rank <- 1:nrow(data_sorted)
# 2) for each stop
#     -> compute the proportion of stops that have greater or equal estimated probability
#     -> compute proportion of all positive cases contained in that subset.

# STEP 6: Generate a calibration plot (like we covered in class)
# round the model predictions to the nearest percentage point.
data_calibration <- data.frame(
  id = 1:nrow(test_y),
  pred_prob = test_probs,
  actual_y = test_y) |>
  mutate(
    bin = round(pred_prob,2)) |>
  
  group_by(bin) |>
  summarize(
    mean_pred = mean(pred_prob),
    mean_actual = mean(actual_y),
    count_per_bin = n()
  ) |> ungroup()


# For each resulting bin of rounded predictions, 
#     -> plot the average model prediction on the x-axis
#     -> plot the empirical frequency of positive outcomes on the y-axis 
# points closer to the diagonal correspond to better calibration; make sure to plot the 45 degree line as well. 
# each point's size represents the total number of events in that bin (to see the distribution of model predictions)

ggplot(data = data_calibration, aes(x = mean_pred, y = mean_actual, group = bin)) +
  geom_point(aes(size = count_per_bin), alpha = .5, color = "black") +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed") + 
  labs(title = "Calibration plot",
       subtitle= "ICE deportation data looking at circular transfers",
       y = "Empirical probability", 
       x = "Model estimated probability") +
  scale_x_continuous(limits = c(0,1), transform = "sqrt") +
  scale_y_continuous(limits = c(0,1), transform = "sqrt") +
  theme_minimal()

# The recall-at-k plot shows that the recall is pretty consistent at all levels of the variables’ percentages, though there is a slight bowing in the middle upwards, indicating that percent of stops increases faster than the percent of force used.

# The calibration plot shows that the model estimated probability somewhat follows the empirical probability of the data, though it bends around the empirical probability=.25 mark, where it returns higher estimated probabilities (between .25-.5) than the empirical probability (stuck at .25). Unlike the calibration plot we looked at in class, this calibration plot has more uniformly sized bin sizes, and they are more consistently grouped around a single area (0.15-0.5) than the one in class, which had a second grouping towards the higher probabilities. Please note that my probabilities are out of 1.0 rather than out of 100%
