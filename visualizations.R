# setwd("~/Documents/fall 26/messy data/deportation final project")
stays <- readRDS("Data/stays_clean.rds")
stints <- readRDS("Data/stints_clean.rds")
results_long <- readRDS("Data/results_long.rds")
cleaning_report <- readRDS("Data/cleaning_report.rds")


library(tidyverse)
library(scales)
library(grid)

# distribution of stints plot
# fix the y axis so it's more readable
library(ggplot2)
library(scales)

average_stints <- mean(stays$n_stints)
median_stints  <- median(stays$n_stints)
cap <- 10  # stays with 10+ stints share one bar

n_stints_plot <- ggplot(stays, aes(x = pmin(n_stints, cap))) +
  geom_bar(aes(y = after_stat(count / sum(count))),
           width = 0.85, fill = "#837A75") +
  geom_text(aes(y = after_stat(count / sum(count)),
                label = after_stat(percent(count / sum(count), accuracy = 0.1))),
            stat = "count", vjust = -0.5, size = 3) +
  geom_vline(xintercept = average_stints, color = "cornflowerblue",
             linewidth = 1, linetype = "dashed") +
  annotate("text", x = average_stints + 0.1, y = Inf,
           label = paste("Mean =", round(average_stints, 2)),
           hjust = 0, vjust = 1.5, color = "black") +
  scale_x_continuous(breaks = 1:cap,
                     labels = c(1:(cap - 1), paste0(cap, "+"))) +
  scale_y_continuous(labels = label_percent(),
                     expand = expansion(mult = c(0, 0.12))) +
  labs(x = "Facility stints per detention stay",
       y = "Share of stays",
       title = "Number of Facility Stints per Detention Stay",
       subtitle = paste0("N = ", comma(nrow(stays)),
                         " stays; median = ", median_stints)) +
  theme_minimal() +
  theme(panel.grid.major.x = element_blank(),
        panel.grid.minor = element_blank())

print(n_stints_plot)

# keeps your integer column; the labels are only for the plot
threat_data <- stints %>%
  mutate(threat_label = factor(case_threat_level,
                               levels = c(0, 3, 2, 1),
                               labels = c("No conviction",
                                          "Level 3\n(least severe)",
                                          "Level 2",
                                          "Level 1\n(most severe)")),
         threat_label = fct_na_value_to_level(threat_label, "Missing")) %>%
  count(threat_label) %>%
  mutate(share = n / sum(n))

threat_level_distribution <- ggplot(threat_data, aes(x = threat_label, y = share)) +
  geom_col(fill = "#837A75", width = 0.8) +
  geom_text(aes(label = paste0(percent(share, accuracy = 0.1),
                               "\n(", comma(n), ")")),
            vjust = -0.2, size = 3, lineheight = 0.9) +
  scale_y_continuous(labels = label_percent(),
                     expand = expansion(mult = c(0, 0.15))) +
  labs(x = "Case threat level",
       y = "Share of stints",
       title = "Facility Stints by Case Threat Level") +
  theme_minimal() +
  theme(panel.grid.major.x = element_blank(),
        panel.grid.minor = element_blank())

print(threat_level_distribution)


# citizenship plot
library(sf)
library(rnaturalearth)
library(countrycode)
library(scales)

#total stints by country of citizenship 

country_counts <- stints %>%
  mutate(citizenship_country = as.character(citizenship_country)) %>%
  count(citizenship_country, name = "n") %>%
  mutate(iso3 = countrycode(citizenship_country, "country.name", "iso3c"))

world <- ne_countries(scale = "medium", returnclass = "sf")

world_counts <- world %>%
  left_join(country_counts, by = c("adm0_a3" = "iso3"))


citizenship_map <- ggplot(world_counts) +
  geom_sf(aes(fill = n), color = "white", linewidth = 0.1) +
  scale_fill_viridis_c(option = "turbo",
                       labels = comma,
                       na.value = "grey90",   # countries with no stints
                       direction = -1,
                       name = "Stints") +
  coord_sf(crs = "+proj=robin") +             # Robinson projection looks less stretched
  labs(title = "Stints by Country of Citizenship") +
  theme_void() +
  theme(legend.position = "bottom",
        legend.key.width = unit(2, "cm"),
        plot.title = element_text(hjust = 0.5, face = "bold"))

print(citizenship_map)

# CIRCULAR-TRANSFER PLOTS 
library(dplyr)
library(ggplot2)
library(ggrepel)
library(scales)

plot_circular_transfers <- function(
    stays_clean = NULL,   # your FULL cleaned stays data frame
    labels_file = NULL,     # NULL = find the labels file automatically
    names_file  = NULL,     # NULL = find stays_clean_dev.rds (facility names)
    out_dir     = "figures",              # NULL = don't save any files
    funnel_days = Inf,                    # 30 = only returns within 30 days
    min_stays   = 50,                     # smallest facility in the funnel
    first_month = as.Date("2022-10-01"),
    term_start  = as.Date("2025-01-20")) {
  
  # Search the working folder, then the home folder; take the largest copy
  find_file <- function(name) {
    pattern <- paste0("^", gsub(".", "\\.", name, fixed = TRUE), "$")
    for (folder in c(getwd(), path.expand("~"))) {
      hits <- list.files(folder, pattern, recursive = TRUE, full.names = TRUE)
      if (length(hits) > 0) return(hits[which.max(file.size(hits))])
    }
    NULL
  }
  if (is.null(labels_file))
    labels_file <- find_file("ice_direct_return_labels.parquet")
  if (is.null(labels_file)) {
    if (!interactive()) stop("Could not find ice_direct_return_labels.parquet")
    message("Choose ice_direct_return_labels.parquet in the window.")
    labels_file <- file.choose()
  }
  message("Using: ", labels_file)
  if (is.null(stays_clean) && is.null(names_file))
    names_file <- find_file("stays_clean_dev.rds")
  
  if (!is.null(out_dir)) dir.create(out_dir, showWarnings = FALSE)
  save_plot <- function(plot, file, width, height) {
    if (!is.null(out_dir))
      ggsave(file.path(out_dir, file), plot, width = width, height = height,
             dpi = 300, bg = "white")
  }
  
  # Rebuild each stay's facility sequence 
  # The labels file has one row per arrival from the 2nd facility onward.
  arr <- arrow::read_parquet(labels_file, col_select = c(
    "stay_id", "stay_start", "visit_number", "arrived_at",
    "origin_code", "destination_code"))
  
  second <- arr |> filter(visit_number == 2)   # its origin = first facility
  
  visits <- bind_rows(
    second |> transmute(stay_id, visit_number = 1, code = origin_code,
                        at = stay_start),
    arr |> transmute(stay_id, visit_number = as.numeric(visit_number),
                     code = destination_code, at = arrived_at)
  ) |>
    filter(!grepl("HOLD", code)) |>
    arrange(stay_id, visit_number)
  
  # drop back-to-back repeats of the same facility
  keep <- visits$stay_id != lag(visits$stay_id, default = "") |
    visits$code    != lag(visits$code,    default = "")
  visits <- visits[keep, ]
  
  # first time each circular stay gets back to an earlier facility
  returns <- visits[duplicated(visits[c("stay_id", "code")]), ]
  returns <- returns[!duplicated(returns$stay_id), c("stay_id", "at")]
  names(returns)[2] <- "returned_at"
  
  # Denominator: all stays if available 
  if (!is.null(stays_clean)) {
    stays <- stays_clean |>
      transmute(stay_id = stay_ID, start = stay_book_in_date_time,
                facility = detention_facility_code_first,
                facility_name = as.character(detention_facility_first)) |>
      distinct(stay_id, .keep_all = TRUE)
    POP <- "all detention stays"
    stopifnot("stays_clean looks like a sample or subset, not the full data" =
                mean(returns$stay_id %in% stays$stay_id) > 0.9)
  } else {
    stays <- second |> transmute(stay_id, start = stay_start,
                                 facility = origin_code)
    lookup <- if (!is.null(names_file) && file.exists(names_file)) {
      readRDS(names_file) |>
        distinct(facility = detention_facility_code_first,
                 facility_name = as.character(detention_facility_first)) |>
        distinct(facility, .keep_all = TRUE)
    } else tibble(facility = character(), facility_name = character())
    stays <- stays |> left_join(lookup, by = "facility")
    POP <- "stays with at least one transfer"
    message("NOTE: no stays_clean supplied. Rates use only ", POP, ".")
  }
  
  stays <- stays |>
    left_join(returns, by = "stay_id") |>
    mutate(
      days_to_return = as.numeric(difftime(returned_at, start, units = "days")),
      ever = !is.na(days_to_return),
      w30  = ever & days_to_return <= 30,
      month = as.Date(format(start, "%Y-%m-01", tz = "UTC"))
    )
  
  # Monthly trend
  # Drop the last month: it is only partly observed.
  monthly <- stays |>
    filter(month >= first_month, month < max(month, na.rm = TRUE)) |>
    group_by(month) |>
    summarise(bookins = n(), ever = mean(ever), w30 = mean(w30),
              .groups = "drop") |>
    mutate(mid = month + 14)   # plot mid-month so the Jan 20 line sits correctly
  
  labs_rate <- c("Ever circular (recent months still incomplete)",
                 "Circular within 30 days (comparable across months)")
  rate_long <- bind_rows(
    monthly |> transmute(mid, value = ever, series = labs_rate[1]),
    monthly |> transmute(mid, value = w30,  series = labs_rate[2]))
  
  term_line <- geom_vline(xintercept = term_start, linetype = "dashed")
  x_axis <- scale_x_date(breaks = seq(first_month, max(monthly$mid), "6 months"),
                         limits = c(first_month, max(monthly$mid) + 20),
                         date_labels = "%b %Y",
                         expand = expansion(mult = 0.01))
  base <- theme_minimal(base_size = 12) +
    theme(legend.position = "top", panel.grid.minor = element_blank(),
          plot.title.position = "plot")
  cols <- setNames(c("grey60", "#b2182b"), labs_rate)
  
  p1 <- ggplot(rate_long, aes(mid, value, colour = series)) +
    term_line +
    geom_line(linewidth = 0.9) + geom_point(size = 1.5) +
    annotate("text", x = term_start + 12, y = Inf, vjust = 1.5, hjust = 0,
             size = 3.3, label = "Jan 20, 2025:\nsecond Trump term") +
    x_axis +
    scale_y_continuous(labels = percent_format(accuracy = 1), limits = c(0, NA),
                       expand = expansion(mult = c(0, 0.12))) +
    scale_colour_manual(values = cols) +
    labs(title = "Circular-transfer rate by month of book-in",
         subtitle = paste("Share of", POP),
         x = NULL, y = "Circular-transfer rate", colour = NULL) +
    base
  save_plot(p1, "01_circular_rate_monthly.png", 10, 5.5)
  
  # Rate and book-ins, stacked panels with their own y-axes
  panels <- c("Circular-transfer rate", "Monthly book-ins")
  both <- bind_rows(
    rate_long |> mutate(panel = panels[1]),
    monthly |> transmute(mid, value = bookins, series = NA, panel = panels[2])
  ) |> mutate(panel = factor(panel, levels = panels))
  
  p2 <- ggplot(both, aes(mid, value)) +
    geom_col(data = filter(both, panel == panels[2]),
             fill = "grey70", width = 25) +
    geom_line(data = filter(both, panel == panels[1]),
              aes(colour = series), linewidth = 0.9) +
    term_line +
    facet_wrap(~panel, ncol = 1, scales = "free_y",
               labeller = label_value) +
    x_axis +
    scale_y_continuous(limits = c(0, NA), labels = function(v)
      if (max(v, na.rm = TRUE) <= 1) percent(v) else comma(v)) +
    scale_colour_manual(values = cols, breaks = labs_rate) +
    labs(title = "Circular-transfer rate and book-ins by month",
         subtitle = paste("Population:", POP, "| dashed line = Jan 20, 2025"),
         x = NULL, y = NULL, colour = NULL) +
    base + theme(strip.text = element_text(face = "bold", hjust = 0))
  save_plot(p2, "02_rate_and_bookins.png", 10, 7.5)
  
  # Funnel plot by first facility
  fac <- stays |>
    filter(!is.na(facility), month >= first_month) |>
    mutate(hit = ever & coalesce(days_to_return <= funnel_days, FALSE)) |>
    group_by(facility) |>
    summarise(name = first(facility_name), n = n(), k = sum(hit),
              .groups = "drop")
  
  p0 <- sum(fac$k) / sum(fac$n)              # overall rate
  fac <- fac |> filter(n >= min_stays) |>
    mutate(rate = k / n,
           se = sqrt(p0 * (1 - p0) / n),
           z = (rate - p0) / se,
           p_upper = pbinom(k - 1, n, p0, lower.tail = FALSE))

  zq  <- quantile(fac$z, c(0.1, 0.9))
  phi <- mean(pmin(pmax(fac$z, zq[1]), zq[2])^2)
  w   <- 1 / fac$se^2
  I   <- nrow(fac)
  tau2 <- max(0, (I * phi - (I - 1)) / (sum(w) - sum(w^2) / sum(w)))
  
  fac <- fac |>
    mutate(z_adj = (rate - p0) / sqrt(se^2 + tau2),
           flag = case_when(
             z_adj > qnorm(0.999)  ~ "Outlier even allowing for facility variation",
             p_upper < 0.001       ~ "Above chance range (99.8%)",
             TRUE                  ~ "Not flagged as high"))
  
  binom_limit <- function(q, n, p) {
    k <- qbinom(q, n, p)
    (k - (pbinom(k, n, p) - q) / dbinom(k, n, p)) / n
  }
  grid <- tibble(n = unique(round(exp(seq(log(min_stays), log(max(fac$n)),
                                          length.out = 300)))))
  levels_q <- c("95%" = 0.95, "99.8%" = 0.998)
  curves <- bind_rows(lapply(names(levels_q), function(l) {
    tail <- (1 - levels_q[[l]]) / 2
    tibble(n = grid$n, limit = l,
           lo = pmax(binom_limit(tail, grid$n, p0), 0),
           hi = binom_limit(1 - tail, grid$n, p0))
  }))
  adj <- grid |>
    mutate(half = qnorm(0.999) * sqrt(p0 * (1 - p0) / n + tau2),
           lo = pmax(p0 - half, 0), hi = p0 + half)
  
  p3 <- ggplot(fac, aes(n, rate)) +
    geom_hline(yintercept = p0, colour = "grey40") +
    geom_line(data = curves, aes(y = lo, linetype = limit), colour = "grey35") +
    geom_line(data = curves, aes(y = hi, linetype = limit), colour = "grey35") +
    geom_line(data = adj, aes(y = hi), colour = "#b2182b", linewidth = 0.7) +
    geom_point(aes(colour = flag), alpha = 0.75, size = 1.8) +
    geom_text_repel(
      data = fac |> filter(z_adj > qnorm(0.999)) |>
        slice_max(z_adj, n = 12),
      aes(label = facility), size = 3, max.overlaps = Inf, seed = 1) +
    scale_x_log10(labels = comma) +
    scale_y_continuous(labels = percent_format(accuracy = 1),
                       limits = c(0, max(fac$rate) * 1.08)) +
    scale_colour_manual(values = c(
      "Outlier even allowing for facility variation" = "#b2182b",
      "Above chance range (99.8%)" = "#ef8a62",
      "Not flagged as high" = "grey65")) +
    scale_linetype_manual(values = c("95%" = "dotted", "99.8%" = "dashed")) +
    labs(title = "Circular-transfer rate by first facility",
         subtitle = paste0(
           "Share of ", POP, "; overall ", percent(p0, accuracy = 0.1),
           ". Grey curves: chance alone. Red curve: 99.8% limit with ",
           "between-facility variation."),
         x = "Number of stays starting at the facility (log scale)",
         y = "Circular-transfer rate", colour = NULL,
         linetype = "Chance limits") +
    base + theme(legend.box = "vertical")
  save_plot(p3, "03_facility_funnel.png", 11, 7.5)
  
    outliers <- fac |>
    filter(flag != "Not flagged as high") |>
    arrange(desc(z_adj)) |>
    transmute(facility, name, stays = n, circular_stays = k,
              rate = round(rate, 4), expected = round(n * p0),
              times_expected = round(rate / p0, 2),
              z_chance = round(z, 1), z_adjusted = round(z_adj, 1), flag)
  if (!is.null(out_dir))
    write.csv(outliers, file.path(out_dir, "facility_outliers.csv"),
              row.names = FALSE)
  
  list(trend = p1, trend_bookins = p2, funnel = p3,
       outliers = outliers, monthly = monthly)
}

circ <- plot_circular_transfers(
  stays_clean = if (exists("stays_clean")) stays_clean else NULL)

print(circ$trend)
print(circ$trend_bookins)
print(circ$funnel)
print(head(circ$outliers, 15))