# ------------------------------------------------------------------
# "790 million people in Sub-Saharan Africa have a mobile broadband
#  signal and still don't use mobile internet"
# Twitter/X visual (16:9). Light style, as in Toyota Diesel.
# ggplot2 extensions: ggpattern (striped usage-gap segments), ggforce
# (outline that marks the Sub-Saharan Africa row), ggtext (coloured text).
#
# Data: GSMA, The State of Mobile Internet Connectivity 2025, Figure 4
# "State of mobile internet connectivity by region, 2024" (p. 13).
# Each region splits 100% of its population into:
#   connected    = uses mobile internet
#   usage gap    = lives under mobile broadband coverage but doesn't use it
#   coverage gap = lives outside mobile broadband coverage
# Output: PNG at 3200 x 1800.
#
# By @RProDigest · 26.12.2026
# ------------------------------------------------------------------

if (!l10n_info()$`UTF-8`) {
  for (loc in c("C.UTF-8", "en_US.UTF-8", "en_ZA.UTF-8", "English_United States.utf8")) {
    if (suppressWarnings(Sys.setlocale("LC_CTYPE", loc)) != "") break
  }
}
library(tidyverse)
library(ggpattern)   # pattern fills
library(ggforce)     # geom_mark_rect()
library(ggtext)      # markdown text

# ---- Data ------------------------------------------------------------------
# Percent of population, 2024. People (millions) for Sub-Saharan Africa
# are in `ssa_people` below.
# CHECK BEFORE POSTING: the Middle East & North Africa row was read from a
# flattened copy of Figure 4, where 51% and 46% could not be told apart.
# Confirm which is "connected" against the chart in the PDF.
gaps <- tribble(
  ~region,                       ~connected, ~usage, ~coverage,
  "North America",                81,         18,     1,
  "Europe & Central Asia",        77,         22,     1,
  "East Asia & Pacific",          76,         23,     1,
  "Latin America & Caribbean",    63,         32,     5,
  "Middle East & North Africa",   51,         46,     3,   # check, see above
  "South Asia",                   50,         46,     4,
  "Sub-Saharan Africa",           25,         65,    10,
  "World",                        58,         38,     4
)
stopifnot(all(rowSums(gaps[, -1]) == 100))

ssa_people <- c(connected = 300, usage = 790, coverage = 120)   # millions, Figure 4

# World on top, then regions from most to least connected
region_order <- c("World", gaps |> filter(region != "World") |> arrange(desc(connected)) |> pull(region))

bars <- gaps |>
  pivot_longer(-region, names_to = "part", values_to = "pct") |>
  mutate(
    part = factor(part, levels = c("connected", "usage", "coverage")),
    pos  = length(region_order) + 1 - match(region, region_order)      # World at the top
  ) |>
  arrange(region, part) |>
  group_by(region) |>
  mutate(xmax = cumsum(pct), xmin = xmax - pct) |>
  ungroup() |>
  mutate(
    pos  = if_else(region == "World", pos + 0.35, pos),  # a little air under World
    ymin = pos - 0.32, ymax = pos + 0.32,
    lab  = if_else(pct >= 5, paste0(pct, "%"), "")
  )

ssa_pos <- bars$pos[bars$region == "Sub-Saharan Africa"][1]

# ---- Look ------------------------------------------------------------------
ink   <- "#1B1E21"
blue  <- "#216ECB"
pale  <- "#CFE0F5"
gray  <- "#8A8F93"
dark  <- "#5B6166"
bg    <- "#FBFBFA"
installed <- systemfonts::system_fonts()$family
font  <- if ("Inter" %in% installed) "Inter" else "sans"

fills <- c(connected = blue, usage = pale, coverage = dark)
txt   <- c(connected = "white", usage = "#1F4E8C", coverage = "white")

col_txt <- function(x, col) sprintf("<b style='color:%s'>%s</b>", col, x)

title <- paste0(
  ssa_people["usage"], " million people in Sub-Saharan Africa have a signal ",
  "and still don't use mobile internet"
)
subtitle <- paste0(
  "Share of each region's population in 2024 that is ", col_txt("connected", blue), ", ",
  "covered by mobile broadband but not using it (", col_txt("usage gap", "#4A86D0"), "), ",
  "or outside coverage (", col_txt("coverage gap", dark), ").<br>",
  "In Sub-Saharan Africa only 10% lack a signal. 65% have one and are offline, the widest usage gap of any region."
)
caption <- paste0(
  "<b>Source:</b> GSMA, The State of Mobile Internet Connectivity 2025, Figure 4 (2024 data)",
  "<br><b>Plotted by @RProDigest</b> &nbsp;·&nbsp; 26.12.2026"
)

# ---- Plot ------------------------------------------------------------------
p <- ggplot(bars) +
  geom_rect_pattern(
    aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax,
        fill = part, pattern = part),
    colour = bg, linewidth = 0.8,
    pattern_fill = "#8DB4E6", pattern_colour = NA, pattern_angle = 45,
    pattern_density = 0.35, pattern_spacing = 0.012
  ) +
  geom_text(aes(x = (xmin + xmax) / 2, y = pos, label = lab, colour = part),
            family = font, fontface = "bold", size = 4.6) +
  geom_text(data = distinct(bars, region, pos),
            aes(x = -2, y = pos, label = region,
                fontface = if_else(region %in% c("Sub-Saharan Africa", "World"), "bold", "plain")),
            hjust = 1, family = font, size = 4.9, colour = ink) +
  # mark the Sub-Saharan Africa row (outline only, no label)
  geom_mark_rect(data = tibble(x = c(0, 100), y = ssa_pos + c(-0.32, 0.32)),
                 aes(x, y), expand = unit(2.2, "mm"), radius = unit(1.5, "mm"),
                 colour = ink, linewidth = 0.7, fill = NA) +
  scale_fill_manual(values = fills, guide = "none") +
  scale_colour_manual(values = txt, guide = "none") +
  scale_pattern_manual(values = c(connected = "none", usage = "stripe", coverage = "none"),
                       guide = "none") +
  scale_x_continuous(limits = c(-36, 101), breaks = c(0, 25, 50, 75, 100),
                     labels = \(x) paste0(x, "%"), expand = expansion(0)) +
  scale_y_continuous(expand = expansion(add = 0.5)) +
  coord_cartesian(clip = "off") +
  labs(title = title, subtitle = subtitle, caption = caption, x = NULL, y = NULL) +
  theme_minimal(base_family = font, base_size = 15) +
  theme(
    plot.background  = element_rect(fill = bg, colour = NA),
    panel.background = element_rect(fill = bg, colour = NA),
    panel.grid       = element_blank(),
    axis.text.y      = element_blank(),
    axis.text.x      = element_text(colour = gray, size = 12, margin = margin(t = 4)),
    plot.title.position   = "plot",
    plot.caption.position = "plot",
    plot.title    = element_textbox_simple(face = "bold", size = 26, colour = ink,
                                           lineheight = 1.1, margin = margin(b = 10)),
    plot.subtitle = element_markdown(size = 14, colour = "#4A4F54",
                                     lineheight = 1.35, margin = margin(b = 14)),
    plot.caption  = element_markdown(size = 11, colour = gray, hjust = 0,
                                     lineheight = 1.35, margin = margin(t = 14)),
    plot.margin   = margin(30, 40, 22, 30)
  )

# ---- Export ----------------------------------------------------------------
# Saves into Plots/ whether you run it from the project folder or from Code/
plots_dir <- if (dir.exists("Plots")) "Plots" else if (dir.exists("../Plots")) "../Plots" else "."
out <- file.path(plots_dir, "usage_gap.png")
# 12 x 6.75 in at 800/3 dpi = 3200 x 1800 px (16:9 for X/Twitter)
ggsave(out, p, width = 12, height = 6.75, dpi = 800 / 3,
       device = ragg::agg_png, bg = bg)
message("Saved: ", normalizePath(out))
