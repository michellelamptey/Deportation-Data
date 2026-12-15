# constants from load_data.R
SEED <- 812L
THREADS <- 6L
MEMORY_LIMIT <- "7GB"
EARLY_FALLBACK <- 0.062                      # his early-history fallback rate
POOLING <- c(origin = 20, destination = 20)  # his pooling strengths (route 5 and recent route 10 are not used at book-in)
RATE_COLS <- c("asof_rate", "origin_rate", "destination_rate")
TIME_COLS <- c("book_in_hour", "book_in_weekday", "calendar_day")
COUNT_COLS <- c("origin_labels", "destination_labels", "destination_arrivals_30d", "previous_person_arrivals")
HISTORY_FEATURES <- c(RATE_COLS, TIME_COLS, COUNT_COLS)
ORIGINAL_LABEL_COUNTS <- c(arrivals = 1823112, resolved = 1736306, positives = 108103)
