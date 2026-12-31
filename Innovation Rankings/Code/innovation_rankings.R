# ------------------------------------------------------------------
# Global Innovation Index ranks, 2020-2026
# Twitter/X visual (4:3). A redraw of The Economist's "Don't get it
# twisted" bump chart (Oct 2026), in the light style of Toyota Diesel.
#
# What changes from the original:
#   * colour carries meaning: blue rose, orange fell, grey held,
#     measured from 2020 to 2026
#   * every dot shows its rank, so no counting rows
#   * names and ranks at both ends, with the net change on the right
#   * economies that left or entered the top 15 (Ireland, Canada,
#     Japan, Hong Kong, Israel) are followed below 15th, not cut off
#
# Source: WIPO, Global Innovation Index 2020 to 2026, overall ranks as
# published in each edition's press release. Ireland's ranks outside
# the top 20 (2022, 2023) are from WIPO's GII country profiles.
#
# ggplot2 extensions: ggbump (curved bump lines), ggtext (coloured
# title, subtitle and caption).
#
# By @RProDigest · 31.12.2026
# ------------------------------------------------------------------

if (!l10n_info()$`UTF-8`) {
  for (loc in c("C.UTF-8", "en_US.UTF-8", "en_ZA.UTF-8", "English_United States.utf8")) {
    if (suppressWarnings(Sys.setlocale("LC_CTYPE", loc)) != "") break
  }
}
library(tidyverse)
library(ggbump)
library(ggtext)

# ---- Data ------------------------------------------------------------------
# Overall GII rank of every economy that was in the top 15 in at least one
# edition from 2020 to 2026 (17 economies).
ranks <- tribble(
  ~economy,          ~`2020`, ~`2021`, ~`2022`, ~`2023`, ~`2024`, ~`2025`, ~`2026`,
  "Switzerland",           1,       1,       1,       1,       1,       1,       1,
  "Sweden",                2,       2,       3,       2,       2,       2,       2,
  "United States",         3,       3,       2,       3,       3,       3,       3,
  "United Kingdom",        4,       4,       4,       4,       5,       6,       6,
  "Netherlands",           5,       6,       5,       7,       8,       8,       7,
  "Denmark",               6,       9,      10,       9,      10,       9,       9,
  "Finland",               7,       7,       9,       6,       7,       7,       8,
  "Singapore",             8,       8,       7,       5,       4,       5,       5,
  "Germany",               9,      10,       8,       8,       9,      11,      11,
  "South Korea",          10,       5,       6,      10,       6,       4,       4,
  "Hong Kong",            11,      14,      14,      17,      18,      15,      14,
  "France",               12,      11,      12,      11,      12,      13,      13,
  "Israel",               13,      15,      16,      14,      15,      14,      15,
  "China",                14,      12,      11,      12,      11,      10,      10,
  "Ireland",              15,      19,      23,      22,      19,      18,      19,
  "Japan",                16,      13,      13,      13,      13,      12,      12,
  "Canada",               17,      16,      15,      15,      14,      17,      16
)

# ---- Look ------------------------------------------------------------------
ink    <- "#1B1E21"
blue   <- "#216ECB"   # rose
orange <- "#D9661F"   # fell
held   <- "#5B6166"   # held
gray   <- "#8A8F93"
light  <- "#E7EAEC"
bg     <- "#FBFBFA"
trend_col <- c(rose = blue, fell = orange, held = held)
installed <- systemfonts::system_fonts()$family
font  <- if ("Inter" %in% installed) "Inter" else "sans"

d <- ranks |>
  pivot_longer(-economy, names_to = "year", values_to = "rank",
               names_transform = as.integer) |>
  group_by(economy) |>
  mutate(
    change = first(rank) - last(rank),          # positive = climbed
    trend  = case_when(change > 0 ~ "rose", change < 0 ~ "fell", .default = "held"),
    col    = trend_col[trend],
    riser  = trend == "rose"
  ) |>
  ungroup()

ends <- d |>
  filter(year %in% c(min(year), max(year))) |>
  mutate(
    side   = if_else(year == min(year), "left", "right"),
    delta  = case_when(change > 0 ~ paste0("+", change),
                       change < 0 ~ as.character(change),
                       .default   = "=")
  )

col_txt <- function(x, col) sprintf("<span style='color:%s'>%s</span>", col, x)

title <- paste0(
  col_txt("South Korea, China, Japan and Singapore", blue),
  " made the biggest climbs in the innovation rankings. Most of Europe ",
  col_txt("slipped", orange), "."
)
subtitle <- paste0(
  "Global Innovation Index rank, 2020-2026, for the 17 economies that made the top 15 in at least one year. ",
  "Colour shows the change from 2020 to 2026: ",
  "<b style='color:", blue, "'>rose</b>, ",
  "<b style='color:", orange, "'>fell</b> or ",
  "<b style='color:", held, "'>held</b>.<br>",
  "Switzerland, Sweden and the United States have taken the top three places in every edition."
)
caption <- paste0(
  "<b>Source:</b> WIPO, Global Innovation Index 2020-2026, overall ranks as published in each edition. ",
  "WIPO notes that changes in method and data affect year-on-year comparisons.<br>",
  "Gaps below 15th are economies not shown, such as Estonia and Austria. ",
  "Redrawn from a chart in The Economist (October 2026).",
  "<br><b>Plotted by @RProDigest</b> &nbsp;·&nbsp; 31.12.2026"
)

# ---- Plot ------------------------------------------------------------------
p <- ggplot(d, aes(year, rank, group = economy, colour = col)) +
  # top-15 boundary
  annotate("segment", x = 2019.35, xend = 2026.65, y = 15.5, yend = 15.5,
           colour = gray, linewidth = .45, linetype = "22") +
  annotate("text", x = 2019.8, y = 17.9, label = "Dashed line:\nbottom of the top 15",
           hjust = 1, vjust = 1, family = font, size = 3.7, colour = gray,
           lineheight = .95) +
  # bump lines: fallers and holders first, risers drawn on top
  geom_bump(data = \(x) filter(x, !riser), smooth = 8,
            linewidth = 1.3, alpha = .55) +
  geom_bump(data = \(x) filter(x, riser), smooth = 8,
            linewidth = 2.4) +
  # a dot per year, with the rank printed inside
  geom_point(data = \(x) filter(x, !riser), size = 6.2,
             shape = 21, fill = bg, stroke = 1.3) +
  geom_point(data = \(x) filter(x, riser), size = 7,
             shape = 21, aes(fill = col), colour = "white", stroke = 1.2) +
  geom_text(aes(label = rank,
                colour = if_else(riser, "white", col)),
            family = font, fontface = "bold", size = 3.15) +
  # names at both ends
  geom_text(data = filter(ends, side == "left"),
            aes(x = year - .2, label = economy,
                fontface = if_else(riser, "bold", "plain")),
            hjust = 1, family = font, size = 4.3, colour = ink) +
  geom_richtext(data = filter(ends, side == "right"),
                aes(x = year + .2,
                    label = paste0(economy, " <span style='color:",
                                   col, "'>", delta, "</span>"),
                    fontface = if_else(riser, "bold", "plain")),
                hjust = 0, family = font, size = 4.3, colour = ink,
                fill = NA, label.colour = NA, label.padding = unit(0, "pt")) +
  scale_colour_identity() +
  scale_fill_identity() +
  scale_x_continuous(breaks = 2020:2026, position = "top",
                     limits = c(2018.25, 2027.85), expand = expansion(0)) +
  scale_y_reverse(limits = c(23.6, .4), expand = expansion(0)) +
  labs(title = title, subtitle = subtitle, caption = caption, x = NULL, y = NULL) +
  coord_cartesian(clip = "off") +
  theme_minimal(base_family = font, base_size = 15) +
  theme(
    plot.background  = element_rect(fill = bg, colour = NA),
    panel.background = element_rect(fill = bg, colour = NA),
    panel.grid       = element_blank(),
    axis.text.y      = element_blank(),
    axis.text.x.top  = element_text(colour = ink, face = "bold", size = 14,
                                    margin = margin(b = 4)),
    plot.title.position   = "plot",
    plot.caption.position = "plot",
    plot.title    = element_textbox_simple(face = "bold", size = 25, colour = ink,
                                           lineheight = 1.1, margin = margin(b = 8)),
    plot.subtitle = element_textbox_simple(size = 14, colour = "#4A4F54",
                                           lineheight = 1.25, margin = margin(b = 12)),
    plot.caption  = element_textbox_simple(size = 10.5, colour = gray,
                                           lineheight = 1.35, margin = margin(t = 14)),
    plot.margin   = margin(28, 40, 20, 40)
  )

# light year guides drawn under everything else
p$layers <- c(
  annotate("segment", x = 2020:2026, xend = 2020:2026, y = .6, yend = 23.4,
           colour = light, linewidth = .5),
  p$layers
)

# Saves into Plots/ whether you run it from the project folder or from Code/
plots_dir <- if (dir.exists("Plots")) "Plots" else if (dir.exists("../Plots")) "../Plots" else "."
out <- file.path(plots_dir, "innovation_rankings.png")
# 12 x 9 in at 800/3 dpi = 3200 x 2400 px (4:3, room for 23 ranks)
ggsave(out, p, width = 12, height = 9, dpi = 800 / 3,
       device = ragg::agg_png, bg = bg)
