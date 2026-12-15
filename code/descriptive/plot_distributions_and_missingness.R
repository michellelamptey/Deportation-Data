# Run from the project root after summarize_data.R. Reads aggregate CSVs only.
source("code/full/initialize_analysis.R")
source("code/full/research_palettes.R")
out <- "data/full/descriptives"
load_table <- function(name) read_csv(file.path(out, paste0(name, ".csv")), show_col_types = FALSE)
cohorts <- load_table("monthly_cohorts")
mix <- load_table("monthly_distributions")
# A release category absent from a fully counted month has zero stays.
mix <- mix |> group_by(measure) |>
  complete(month, category, fill = list(stays = 0, share = 0)) |> ungroup() |>
  arrange(match(category, unique(mix$category)), month)
fields <- load_table("field_missingness")
monthly <- load_table("monthly_missingness")
checks <- mix |> group_by(month, measure) |> summarise(total = sum(stays), .groups = "drop") |>
  left_join(cohorts, by = "month")
stopifnot(all(checks$total == checks$admissions), all(cohorts$durations + cohorts$no_exit == cohorts$admissions),
          all(fields$rows == ifelse(fields$unit == "Stay", sum(cohorts$admissions), sum(cohorts$stints))),
          all(monthly$share >= 0 & monthly$share <= 1))
# July is partial. All aggregate tables and overall distributions retain it.
last_full <- as.Date("2026-06-01")
whole <- cohorts |> filter(month <= last_full)
ink <- research_palettes$grayscale
red <- research_palettes$missingness
pct <- scales::label_percent(accuracy = 1)
number <- scales::label_comma(accuracy = 1)
calendar <- function() scale_x_date(breaks = seq(as.Date("2023-01-01"), last_full, by = "6 months"),
                                    date_labels = "%b %Y", expand = expansion(add = 18))
style <- theme_minimal(base_size = 13) +
  theme(plot.title = element_text(size = 21, face = "bold", colour = ink[6]),
        plot.subtitle = element_text(size = 13, margin = margin(b = 18)),
        plot.caption = element_text(size = 11, hjust = 0, margin = margin(t = 14)),
        plot.title.position = "plot", plot.caption.position = "plot",
        plot.margin = margin(20, 25, 18, 20), panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank(), axis.title = element_blank(),
        axis.text = element_text(colour = ink[5], size = 11),
        strip.placement = "outside", strip.text = element_text(face = "bold", hjust = 0, size = 13),
        panel.spacing = grid::unit(1.2, "lines"), legend.position = "top")
export <- function(plot, name, height = 6, width = 11) {
  ggsave(file.path(out, paste0(name, ".png")), plot + style,
         width = width, height = height, dpi = 200, bg = "white", device = ragg::agg_png)
}
volume <- whole |> transmute(month, Admissions = admissions,
                             `Stints linked to those admissions` = stints) |>
  pivot_longer(-month)
volume_plot <- ggplot(volume, aes(month, value)) +
  geom_col(fill = ink[2], width = 24) + facet_wrap(~name, ncol = 1, scales = "free_y") +
  scale_y_continuous(labels = number, expand = expansion(mult = c(0, .07))) + calendar() +
  labs(title = "Detention stays by month of admission",
       subtitle = "October 2022 through June 2026   /   Each panel has its own count scale.",
       caption = "Stints can occur after the admission month. July 2026 covers only seven days and is omitted from monthly charts.")
export(volume_plot, "01_admissions", 7)
duration_plot <- ggplot(whole, aes(month, median_days)) +
  geom_ribbon(aes(ymin = p25_days, ymax = p75_days), fill = ink[2]) +
  geom_line(colour = ink[5], linewidth = 1.1) + calendar() +
  scale_y_continuous(limits = c(0, NA)) +
  labs(title = "Length of stay among recorded exits",
       subtitle = "Days by admission month   /   The line marks the median and the band spans the 25th to 75th percentiles.",
       caption = "Stays without a recorded exit are excluded. Recent cohorts have had less time to accumulate long completed stays.")
export(duration_plot, "02_duration")

# Retain the order of the original bins and distinguish absent duration from zero.
overall <- mix |> group_by(measure, category) |> summarise(total = sum(stays), .groups = "drop") |>
  filter(total > 0) |> mutate(share = total / sum(cohorts$admissions),
                            category = factor(category, levels = rev(unique(mix$category))))
overall |> write_csv(file.path(out, "overall_distributions.csv"))
overview <- overall |> filter(measure != "Release") |>
  mutate(measure = recode(measure, Age = "Age at admission (approx.)",
                          Days = "Days in detention", Stints = "Stints per stay"))
bars <- ggplot(overview, aes(share, category)) +
  geom_col(aes(fill = category == "Missing"), width = .7, show.legend = FALSE) +
  scale_fill_manual(values = c("FALSE" = ink[2], "TRUE" = red[5])) +
  geom_text(aes(label = scales::percent(share, accuracy = .1)), hjust = -.14, size = 3.8) +
  facet_grid(measure ~ ., scales = "free_y", space = "free_y", switch = "y") +
  scale_x_continuous(labels = pct, expand = expansion(mult = c(0, .17))) +
  labs(title = "Age, duration and stints across all admissions",
       subtitle = "Each bar shows a share of 1,197,620 stays, including admissions through July 7, 2026.",
       caption = "A stint is a facility record. Multiple stints can involve the same facility. Missing duration indicates no recorded exit.")
export(bars, "03_distributions", 9)
# Separate panels keep each series on the same percentage scale.
for (kind in c("Days", "Stints", "Release")) {
  series <- mix |> filter(month <= last_full, measure == kind) |>
    group_by(category) |> filter(sum(stays) > 0) |> ungroup() |>
    mutate(category = factor(category, levels = unique(category)))
  heading <- switch(kind, Days = "Days in detention", Stints = "Stints per stay", Release = "Recorded release status")
  note <- switch(kind, Days = "Missing duration means no recorded exit. Recent admissions have shorter follow-up.",
                 Stints = "Counts use cleaned facility records. A later stint can revisit an earlier facility. Recent stays can still accrue stints.",
                 Release = "The categories come from stay_release_reason_simple. Recent admissions have shorter follow-up.")
  trend <- ggplot(series, aes(month, share)) +
    geom_line(aes(colour = category == "Missing"), linewidth = 1, show.legend = FALSE) +
    scale_colour_manual(values = c("FALSE" = ink[5], "TRUE" = red[5])) +
    facet_wrap(~category, ncol = 2) +
    scale_y_continuous(labels = pct, limits = c(0, NA), n.breaks = 4) +
    scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
    labs(title = paste(heading, "by admission month"),
         subtitle = "Share of all stays admitted each month, October 2022 through June 2026.", caption = note)
  export(trend, switch(kind, Days = "04_days", Stints = "05_stints", Release = "06_release"), 8)
}
# Right-side percentages use all rows, including the partial month.
for (level in c("Stay", "Stint")) {
  lookup <- fields |> filter(unit == level, missing > 0) |>
    mutate(label = if_else(share < .001, "<0.1%", scales::percent(share, accuracy = .1)))
  tiles <- monthly |> filter(unit == level, month <= last_full, field %in% lookup$field) |>
    mutate(field = factor(field, levels = rev(lookup$field)), position = match(month, whole$month))
  chart <- ggplot(tiles, aes(position, field)) +
    geom_tile(aes(fill = share), width = 1, height = .91) +
    geom_text(data = lookup, aes(x = nrow(whole) + 4, label = label), hjust = 1, size = 3.6) +
    scale_fill_gradientn(colours = c("#E6E6E6", red[2:5]), limits = c(0, 1), labels = pct,
                         name = "Missing share", guide = guide_colourbar(barwidth = 17)) +
    scale_x_continuous(position = "top", breaks = seq(4, nrow(whole), 6),
                 labels = format(whole$month[seq(4, nrow(whole), 6)], "%b %Y"), expand = expansion(add = .1)) +
    labs(title = paste(level, "records with missing values"),
         subtitle = "Tiles show monthly shares by stay admission date. The right column includes all admissions through July 7, 2026.",
         caption = "Only fields with gaps are shown. Missing values include inapplicable fields and events that may not yet have occurred.")
  export(chart, if (level == "Stay") "07_stay_missingness" else "08_stint_missingness",
         height = 2.5 + .26 * nrow(lookup), width = 14)
}
