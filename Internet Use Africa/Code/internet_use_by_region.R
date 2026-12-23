# ------------------------------------------------------------------
# Internet use by ITU region, 2020 vs 2026
# Twitter/X visual (16:9). Light style, same look as the Toyota diesel
# chart: 2020 is the grey baseline and 2026 is blue throughout.
# Pure tidyverse + ggtext. Output: PNG at 3200 x 1800.
#
# Source: ITU, Measuring digital development: Facts and Figures 2026,
# chart "Percentage of individuals using the Internet by region,
# 2020-2026". https://www.itu.int/ff2026
# Gains in percentage points are computed here.
#
# By @RProDigest · 23.12.2026
# ------------------------------------------------------------------

if (!l10n_info()$`UTF-8`) {
  for (loc in c("C.UTF-8", "en_US.UTF-8", "en_ZA.UTF-8", "English_United States.utf8")) {
    if (suppressWarnings(Sys.setlocale("LC_CTYPE", loc)) != "") break
  }
}
library(tidyverse)
library(ggtext)

# ---- Data ------------------------------------------------------------------
# Share of the population using the Internet (%), ITU Facts and Figures 2026
d <- tribble(
  ~region,        ~y2020, ~y2026,
  "Europe",           84,     93,
  "CIS",              80,     93,
  "Americas",         80,     87,
  "Asia-Pacific",     59,     80,
  "World",            60,     76,
  "Arab States",      60,     74,
  "Africa",           27,     42
) |>
  mutate(
    gain     = y2026 - y2020,
    y        = rev(seq_len(n())),          # first row at the top
    focus    = region == "Africa",
    world    = region == "World",
    lab_2020 = paste0(y2020, "%"),
    lab_2026 = paste0(y2026, "%"),
    lab_gain = sprintf("+%d pts", gain)
  )

# ---- Look ------------------------------------------------------------------
ink   <- "#1B1E21"
blue  <- "#216ECB"
gray  <- "#8A8F93"
light <- "#E7EAEC"
bg    <- "#FBFBFA"
installed <- systemfonts::system_fonts()$family
font  <- if ("Inter" %in% installed) "Inter" else "sans"

blue_txt <- function(x) sprintf("<span style='color:%s'>%s</span>", blue, x)
gray_txt <- function(x) sprintf("<span style='color:%s'>%s</span>", gray, x)

af <- d |> filter(focus)
title <- paste0(blue_txt("Africa"), " is coming online, but most people are still offline")
subtitle <- paste0(
  "Internet use rose from ", gray_txt(af$lab_2020), " in 2020 to ",
  "<b style='color:", blue, "'>", af$lab_2026, " in 2026</b>",
  ". Every other ITU region is at 74% or above."
)
caption <- paste0(
  "<b>Source:</b> ITU, Measuring digital development: Facts and Figures 2026 &nbsp;·&nbsp; ",
  "Share of individuals using the Internet",
  "<br><b>Plotted by @RProDigest</b> &nbsp;·&nbsp; 23.12.2026"
)

# ---- Plot ------------------------------------------------------------------
p <- ggplot(d) +
  # track for each region, 0-100%
  annotate("segment", x = 0, xend = 100, y = d$y, yend = d$y,
           colour = light, linewidth = 5, lineend = "round") +
  # change from 2020 to 2026
  geom_segment(aes(x = y2020, xend = y2026, y = y, yend = y),
               colour = blue, linewidth = 5, lineend = "round", alpha = .18) +
  geom_segment(aes(x = y2020, xend = y2026, y = y, yend = y),
               colour = blue, linewidth = 1) +
  # 2020 marker
  geom_point(aes(x = y2020, y = y), shape = 21, fill = bg, colour = gray,
             size = 5.2, stroke = 1.8) +
  # 2026 marker
  geom_point(aes(x = y2026, y = y), shape = 21, fill = blue, colour = "white",
             size = 6.6, stroke = 1.8) +
  # region names (Africa in blue, World in bold ink)
  geom_text(aes(x = -2.5, y = y, label = region,
                colour = if_else(focus, blue, ink),
                fontface = if_else(focus | world, "bold", "plain")),
            hjust = 1, family = font, size = 5.4) +
  # values
  geom_text(aes(x = y2020 - 2.6, y = y, label = lab_2020), hjust = 1,
            family = font, size = 4.1, colour = gray) +
  geom_text(aes(x = y2026 + 2.6, y = y, label = lab_2026), hjust = 0,
            family = font, fontface = "bold", size = 4.1, colour = blue) +
  # gain column
  geom_text(aes(x = 112, y = y, label = lab_gain,
                size = if_else(focus, 6.2, 4.8)),
            hjust = 0, family = font, fontface = "bold", colour = blue) +
  # key above the tracks
  annotate("point", x = c(0, 14), y = 8.05, shape = 21, size = c(4.4, 5.4),
           stroke = 1.6, colour = c(gray, "white"), fill = c(bg, blue)) +
  annotate("text", x = c(1.8, 15.8), y = 8.05, hjust = 0, family = font,
           size = 4.4, colour = ink, label = c("2020", "2026")) +
  # header for the gain column and the half-online guide
  annotate("text", x = 112, y = 7.7, hjust = 0, family = font, size = 3.9,
           colour = gray, label = "Change") +
  annotate("text", x = 50, y = 7.7, family = font, size = 3.9,
           colour = gray, label = "Half online") +
  scale_colour_identity() +
  scale_size_identity() +
  scale_x_continuous(limits = c(-24, 128), breaks = seq(0, 100, 25),
                     labels = paste0(seq(0, 100, 25), "%"),
                     expand = expansion(0)) +
  scale_y_continuous(limits = c(.4, 8.3), expand = expansion(0)) +
  labs(title = title, subtitle = subtitle, caption = caption,
       x = NULL, y = NULL) +
  theme_minimal(base_family = font, base_size = 15) +
  theme(
    plot.background  = element_rect(fill = bg, colour = NA),
    panel.background = element_rect(fill = bg, colour = NA),
    panel.grid       = element_blank(),
    axis.text.y      = element_blank(),
    axis.text.x      = element_text(colour = gray, size = 12.5,
                                    margin = margin(t = 6)),
    plot.title.position   = "plot",
    plot.caption.position = "plot",
    plot.title    = element_markdown(face = "bold", size = 27, colour = ink,
                                     margin = margin(b = 8)),
    plot.subtitle = element_markdown(size = 15.5, colour = "#4A4F54",
                                     margin = margin(b = 10)),
    plot.caption  = element_markdown(size = 11, colour = gray, hjust = 0,
                                     lineheight = 1.35, margin = margin(t = 18)),
    plot.margin   = margin(30, 40, 22, 40)
  )

# guides drawn under the data: dotted 25/75/100%, stronger 50% "half online"
p$layers <- c(
  annotate("segment", x = c(25, 75, 100), xend = c(25, 75, 100),
           y = .5, yend = 7.5, colour = "#E2E5E8", linewidth = .4,
           linetype = "22"),
  annotate("segment", x = 50, xend = 50, y = .5, yend = 7.5,
           colour = gray, linewidth = .5, linetype = "22"),
  p$layers
)

# Saves into Plots/ whether you run it from the project folder or from Code/
plots_dir <- if (dir.exists("Plots")) "Plots" else if (dir.exists("../Plots")) "../Plots" else "."
out <- file.path(plots_dir, "internet_use_by_region.png")
# 12 x 6.75 in at 800/3 dpi = 3200 x 1800 px (16:9 for X/Twitter)
ggsave(out, p, width = 12, height = 6.75, dpi = 800 / 3,
       device = ragg::agg_png, bg = bg)
