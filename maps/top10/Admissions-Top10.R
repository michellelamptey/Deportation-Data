# Run from the extracted folder. Install once if needed:
# install.packages(c("ggplot2", "sf", "ragg", "systemfonts"))
title <- "Top 10 facilities and routes by admissions and transfers"
subtitle <- "Circle area shows facility admissions. Line thickness shows transfer volume for each direction of travel."
output <- "Admissions-Top10.png"
minimum <- 1000  # The supplied tables start at 1,000 admissions or transfers.

facilities <- read.csv("facilities.csv")
routes <- read.csv("routes.csv")

# A continuous visit counts once, including transfers in and return visits.
points <- subset(facilities, admissions >= minimum)
links <- subset(routes, transfers >= minimum)
points$value <- points$admissions
links$value <- links$transfers

format_value <- function(x) formatC(x, format = "f", digits = 0, big.mark = ",")
circle_key <- c(5000, 40000, 120000)
line_key <- c(1000, 10000, 35000)
headings <- c("Most facility admissions", "Most frequent routes")
keys <- c("Admissions", "Transfers")

source("draw_top10.R", encoding = "UTF-8")
