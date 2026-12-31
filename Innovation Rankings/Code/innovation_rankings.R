# ------------------------------------------------------------------
# Global Innovation Index ranks: where each economy started (2020)
# and where it stands (2026). Twitter/X visual (4:3), light style.
#
# A different view of the same WIPO ranks as the bump chart. It drops
# the year-by-year path and answers one question at a glance: who
# moved up and who moved down? Built on Cara Thompson's advice to use
# colour purposefully, use intuitive orientations (better ranks to the
# right, so a climb moves right), label directly, declutter and give
# everything space to breathe.
#
# Source: WIPO, Global Innovation Index 2020 to 2026, overall ranks as
# published in each edition.
#
# ggplot2 extensions: ggforce (geom_link2(): lines that fade in from
# 2020 to 2026), ggtext (coloured title and labels).
#
# By @RProDigest · 31.12.2026
# ------------------------------------------------------------------

if (!l10n_info()$`UTF-8`) {
  for (loc in c("C.UTF-8", "en_US.UTF-8", "en_ZA.UTF-8", "English_United States.utf8")) {
    if (suppressWarnings(Sys.setlocale("LC_CTYPE", loc)) != "") break
  }
}
library(tidyverse)
library(ggforce)
library(ggtext)

# ---- Data ------------------------------------------------------------------
# GII rank in 2020 and 2026 for the 17 economies that made the top 15 in at
# least one edition from 2020 to 2026.
d <- tribble(
  ~economy,         ~r2020, ~r2026,
  "Switzerland",         1,      1,
  "Sweden",              2,      2,
  "United States",       3,      3,
  "United Kingdom",      4,      6,
  "Netherlands",         5,      7,
  "Denmark",             6,      9,
  "Finland",             7,      8,
  "Singapore",           8,      5,
  "Germany",             9,     11,
  "South Korea",        10,      4,
  "Hong Kong",          11,     14,
  "France",             12,     13,
  "Israel",             13,     15,
  "China",              14,     10,
  "Ireland",            15,     19,
  "Japan",              16,     12,
  "Canada",             17,     16
)

asia_climbers <- c("South Korea", "China", "Japan", "Singapore")
europe_fell   <- c("United Kingdom", "Netherlands", "Denmark", "Finland",
                   "Germany", "France", "Ireland")

# ---- Look ------------------------------------------------------------------
ink    <- "#1B1E21"
blue   <- "#216ECB"
orange <- "#D9661F"
grey   <- "#9EA3A8"
gray   <- "#8A8F93"
light  <- "#ECEEF0"
bg     <- "#FBFBFA"
group_col <- c(asia = blue, europe = orange, other = grey)
installed <- systemfonts::system_fonts()$family
font  <- if ("Inter" %in% installed) "Inter" else "sans"

d <- d |>
  mutate(
    change = r2020 - r2026,                       # positive = climbed
    group  = case_when(economy %in% asia_climbers ~ "asia",
                       economy %in% europe_fell   ~ "europe",
                       .default = "other"),
    col    = group_col[group],
    text_col = if_else(group == "other", "#6B7075", col),
    economy  = fct_reorder(economy, r2026, .desc = TRUE),   # 1st at the top
    y        = as.integer(economy),
    delta    = case_when(change > 0 ~ paste0("up ", change),
                         change < 0 ~ paste0("down ", -change),
                         .default   = "held")
  )

# geom_link2() draws a path per group and fades colour along it
links <- d |>
  filter(change != 0) |>
  select(economy, y, col, group, r2020, r2026) |>
  pivot_longer(c(r2020, r2026), names_to = "year", values_to = "rank") |>
  mutate(alpha = if_else(year == "r2020", .15, 1))

col_txt <- function(x, col) sprintf("<span style='color:%s'>%s</span>", col, x)

title <- paste0(
  col_txt("South Korea, China, Japan and Singapore", blue),
  " climbed the innovation rankings while most of ",
  col_txt("Europe slipped", orange)
)
subtitle <- paste0(
  "Global Innovation Index rank in 2020 (open dot) and 2026 (solid dot), for the 17 economies that made the top 15 in at least one year. ",
  "A solid dot to the right of its open dot is a climb. The years in between are left out."
)
caption <- paste0(
  "<b>Source:</b> WIPO, Global Innovation Index 2020 and 2026, overall ranks as published in each edition. ",
  "WIPO notes that changes in method and data affect year-on-year comparisons.",
  "<br><b>Plotted by @RProDigest</b> &nbsp;·&nbsp; 31.12.2026"
)

# ---- Plot ------------------------------------------------------------------
p <- ggplot(d, aes(y = y)) +
  # rank guides, and the top-15 zone as a pale band
  annotate("rect", xmin = .5, xmax = 15.5, ymin = .4, ymax = 17.6,
           fill = "#F2F4F6", colour = NA) +
  annotate("text", x = 15.35, y = 17.3, label = "top 15", hjust = 0,
           family = font, size = 3.6, colour = gray) +
  # arrows: transparent at 2020, full colour at 2026
  geom_link2(data = links, aes(x = rank, y = y, group = economy, colour = col,
                               alpha = alpha),
             linewidth = 2.2, lineend = "round", n = 60) +
  geom_point(aes(x = r2020), shape = 21, size = 3.4, stroke = 1.2,
             colour = d$col, fill = bg) +
  geom_point(aes(x = r2026), shape = 21, size = 4.6, stroke = 1.1,
             fill = d$col, colour = "white") +
  # name on the left, change on the right of each row
  # name just left of each row's line, change just right of it
  geom_text(aes(x = pmax(r2020, r2026) + .45, label = economy, colour = text_col,
                fontface = if_else(group == "asia", "bold", "plain")),
            hjust = 1, family = font, size = 4.6) +
  geom_text(aes(x = pmin(r2020, r2026) - .45, label = delta, colour = text_col,
                fontface = if_else(group == "asia", "bold", "plain")),
            hjust = 0, family = font, size = 4) +
  scale_colour_identity() +
  scale_alpha_identity() +
  scale_x_reverse(breaks = c(1, 5, 10, 15, 20),
                  labels = c("1st", "5th", "10th", "15th", "20th"),
                  limits = c(22.4, -1.4), expand = expansion(0),
                  position = "top") +
  scale_y_continuous(limits = c(.4, 17.8), expand = expansion(0)) +
  labs(title = title, subtitle = subtitle, caption = caption, x = NULL, y = NULL) +
  coord_cartesian(clip = "off") +
  theme_minimal(base_family = font, base_size = 15) +
  theme(
    plot.background  = element_rect(fill = bg, colour = NA),
    panel.background = element_rect(fill = bg, colour = NA),
    panel.grid       = element_blank(),
    panel.grid.major.x = element_line(colour = light, linewidth = .5),
    axis.text.y      = element_blank(),
    axis.text.x.top  = element_text(colour = gray, size = 13, margin = margin(b = 6)),
    plot.title.position   = "plot",
    plot.caption.position = "plot",
    plot.title    = element_textbox_simple(face = "bold", size = 26, colour = ink,
                                           lineheight = 1.15, margin = margin(b = 10)),
    plot.subtitle = element_textbox_simple(size = 14.5, colour = "#4A4F54",
                                           lineheight = 1.3, margin = margin(b = 16)),
    plot.caption  = element_textbox_simple(size = 10.5, colour = gray,
                                           lineheight = 1.4, margin = margin(t = 16)),
    plot.margin   = margin(32, 44, 22, 44)
  )

# Saves into Plots/ whether you run it from the project folder or from Code/
plots_dir <- if (dir.exists("Plots")) "Plots" else if (dir.exists("../Plots")) "../Plots" else "."
out <- file.path(plots_dir, "innovation_rankings.png")
# 12 x 9 in at 800/3 dpi = 3200 x 2400 px (4:3)
ggsave(out, p, width = 12, height = 9, dpi = 800 / 3,
       device = ragg::agg_png, bg = bg)
