# Run from the extracted folder. Install once if needed:
# install.packages(c("ggplot2", "sf", "ragg", "systemfonts"))
title <- "How often did people return to the facility they left?"
subtitle <- "Percent of departures followed by a return to the origin later in the same stay, after one or more stops."
output <- "Return-rates.png"
minimum <- 1000  # The supplied tables start at 1,000 admissions or transfers.

facilities <- read.csv("facilities.csv")
routes <- read.csv("routes.csv")

# Resolved departures have an observed return or a verified exit.
# Facility totals cover all outbound routes, including routes below the map cutoff.
points <- subset(facilities, resolved >= minimum)
links <- subset(routes, resolved >= minimum)
points$value <- points$returns / points$resolved
links$value <- links$returns / links$resolved

format_value <- function(x) sprintf("%.1f%%", 100 * x)
circle_key <- c(.02, .10, .20)
line_key <- c(.05, .30, .80)
headings <- c("Highest facility return rates", "Highest route return rates")
keys <- c("Facility rate", "Route rate")

source("draw_map.R", encoding = "UTF-8")
