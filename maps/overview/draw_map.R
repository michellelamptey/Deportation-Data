# Shared layout for Admissions.R and Return-rates.R
library(ggplot2)
library(sf)
library(grid)

font <- "Atkinson Hyperlegible Next"
if (!font %in% systemfonts::system_fonts()$family) font <- "sans"
states <- st_sf(geometry = readRDS("states.rds"))
labels <- setNames(facilities$label, facilities$code)

# Marker positions are in Albers kilometres, shifted to separate nearby sites.
# Edit x and y in facilities.csv to move a point and its connected lines.
points <- points[order(-points$value), ]
links <- links[order(-links$value), ]
points$rank <- seq_len(nrow(points))
links$id <- seq_len(nrow(links))

point_size <- function(x) 13 * sqrt(x / max(points$value))
stroke_width <- function(x) 0.14 + 3.7 * (x / max(links$value))^0.68

# Curve each directed link. Give short routes room to clear the markers.
curve_for <- function(i) {
  link <- links[i, ]
  start <- facilities[match(link$from, facilities$code), ]
  end <- facilities[match(link$to, facilities$code), ]
  dx <- end$x - start$x
  dy <- end$y - start$y
  bend <- if (i <= 12) 800 else if (i <= 40) 420 else 210
  t <- seq(0, 1, length.out = 61)
  offset <- t * (1 - t) * max(0.55, bend / sqrt(dx^2 + dy^2))
  data.frame(id = i, t = t, value = link$value,
             x = start$x + t * dx - offset * dy,
             y = start$y + t * dy + offset * dx)
}
paths <- do.call(rbind, lapply(links$id, curve_for))
arrows <- subset(paths, id <= 40 & t >= .50 & t <= .60)
ends <- subset(facilities, code %in% links$to & !code %in% points$code)

# Map layers
map <- ggplot() +
  geom_sf(data = states, fill = "#F6F5F7", colour = "#CBC8CF", linewidth = .24) +
  geom_path(data = paths, aes(x * 1000, y * 1000, group = -id,
            linewidth = stroke_width(value), alpha = .28 + .68 * (value / max(value))^.36),
            colour = "#433955", lineend = "round") +
  geom_path(data = arrows, aes(x * 1000, y * 1000, group = -id),
            colour = "#1E1928", linewidth = .4, arrow = arrow(type = "closed", length = unit(1.7, "mm"))) +
  geom_point(data = ends, aes(x * 1000, y * 1000), shape = 1, colour = "#695F79") +
  geom_point(data = points, aes(x * 1000, y * 1000, size = point_size(value)),
             shape = 21, fill = "#B8B5BC", colour = "#433955", stroke = .45) +
  geom_text(data = head(points, 6), aes(x * 1000, y * 1000, label = rank),
            colour = "black", fontface = "bold", size = 3.3, family = font) +
  scale_size_identity() + scale_linewidth_identity() + scale_alpha_identity() +
  coord_sf(datum = NA, expand = FALSE, xlim = c(-2510000, 2360000), ylim = c(50000, 3230000)) +
  theme_void()

# Title, rankings and legends
write_text <- function(x, y, text, size = 13, bold = FALSE, align = "left", color = "black") {
  grid.text(text, x, y, just = align, gp = gpar(fontfamily = font, fontsize = size,
            fontface = if (bold) "bold" else "plain", col = color))
}

ranking <- function(y, heading, names, values) {
  write_text(.70, y, heading, 17, TRUE)
  rows <- seq_len(min(6, length(values)))
  y <- y - .052 * rows
  grid.segments(.70, y - .019, .70 + .27 * values[rows] / max(values), y - .019,
                gp = gpar(col = "#695F79", lwd = 3))
  write_text(.70, y, names[rows])
  write_text(.97, y, format_value(values[rows]), 13, TRUE, "right")
}

ragg::agg_png(output, width = 17, height = 9, units = "in", res = 240, background = "white")
grid.newpage()
print(map, vp = viewport(x = .345, y = .47, width = .665, height = .78), newpage = FALSE)
write_text(.03, .945, title, 26, TRUE)
write_text(.03, .885, subtitle, 14, color = "#606060")

ranking(.80, headings[1], paste0(points$rank, ".  ", points$label, ", ", points$state), points$value)
ranking(.405, headings[2], paste(labels[links$from], labels[links$to], sep = " -> "), links$value)

write_text(.03, .05, keys[1], 12, TRUE)
write_text(.36, .05, keys[2], 12, TRUE)
x <- c(.12, .20, .28)
grid.circle(x, .05, r = unit(point_size(circle_key) * .375, "mm"),
            gp = gpar(fill = "#B8B5BC", col = "#433955"))
write_text(x + .019, .05, format_value(circle_key), 11)
x <- c(.43, .51, .59)
grid.segments(x, .05, x + .027, .05, gp = gpar(col = "#433955", lwd = stroke_width(line_key) * 2.845))
write_text(x + .034, .05, format_value(line_key), 11)
dev.off()
# Data: ICE detention records, Census Bureau 2024 boundaries and places, GeoNames postal coordinates (geonames.org, CC BY 4.0), adjusted for display.
