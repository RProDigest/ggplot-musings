# ------------------------------------------------------------------
# "Data centres are on course to more than double their electricity use"
# Twitter/X visual (16:9). Dark style, as in Why go Deep and 5G Coverage.
# ggplot2 extensions: patchwork (three panels, one title), ggfx (glow on
# the 2030 bar), ggtext (markdown title and caption).
#
# Data: IEA, Energy and AI (2025), chapter "Energy demand from AI",
# Base Case:
#   world data-centre use ~415 TWh in 2024 (about 1.5% of world
#   electricity), ~945 TWh in 2030 (just under 3%)
#   growth to 2030: United States +240 TWh, China +175 TWh,
#   Europe +45 TWh, Japan +15 TWh
#   per person in 2024: United States ~540 kWh, Africa < 1 kWh
# "Rest of world" growth is computed here as the remainder, so it is
# not an IEA figure.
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
library(patchwork)   # compose panels
library(ggfx)        # filters: outer glow
library(ggtext)      # markdown text

# ---- Palette & type ---------------------------------------------
accent   <- "#3DD9C1"
bg       <- "#0D1117"
ink      <- "#FFFFFF"
ink_soft <- "#A9B3C1"
ink_mute <- "#7D8896"
muted    <- "#2E5E59"

installed <- systemfonts::system_fonts()$family
sans <- if ("Inter" %in% installed) "Inter" else "sans"
mono <- if ("DejaVu Sans Mono" %in% installed) "DejaVu Sans Mono" else "mono"

# ---- 1. Data -----------------------------------------------------
totals <- tibble(
  year = c("2024", "2030"),
  twh  = c(415, 945)
) |>
  mutate(lab = paste(twh, "TWh"), focus = year == "2030")

ratio <- totals$twh[2] / totals$twh[1]

growth <- tribble(
  ~where,            ~add_twh, ~from_iea,
  "United States",    240,      TRUE,
  "China",            175,      TRUE,
  "Europe",            45,      TRUE,
  "Japan",             15,      TRUE
)
growth <- growth |>
  add_row(where = "Rest of world",
          add_twh = diff(totals$twh) - sum(growth$add_twh),   # remainder, computed
          from_iea = FALSE) |>
  mutate(
    where = fct_rev(fct_inorder(where)),
    lab   = paste0("+", add_twh, " TWh", if_else(from_iea, "", "*")),
    fill  = if_else(where %in% c("United States", "China"), accent, muted)
  )

us_china <- sum(growth$add_twh[growth$where %in% c("United States", "China")]) / diff(totals$twh)

per_person <- tribble(
  ~who,             ~kwh, ~lab,
  "United States",  540,  "~540 kWh",
  "Africa",           1,  "< 1 kWh"      # IEA gives "less than 1 kWh"; drawn at 1
) |>
  mutate(who = fct_rev(fct_inorder(who)))

# ---- 2. Shared theme -----------------------------------------------
theme_card <- function() {
  theme_minimal(base_family = sans, base_size = 15) +
    theme(
      plot.background  = element_rect(fill = bg, colour = NA),
      panel.background = element_rect(fill = bg, colour = NA),
      panel.grid       = element_blank(),
      axis.text        = element_blank(),
      axis.title       = element_blank(),
      plot.title       = element_text(family = mono, size = 12, colour = ink_mute,
                                      margin = margin(b = 12)),
      plot.title.position = "plot",
      plot.margin      = margin(6, 14, 6, 14)
    )
}

# ---- 3. Panels -------------------------------------------------------
p_totals <- ggplot(totals, aes(year, twh)) +
  geom_col(data = filter(totals, !focus), fill = muted, width = 0.6) +
  with_outer_glow(
    geom_col(data = filter(totals, focus), fill = accent, width = 0.6),
    colour = accent, sigma = 14, expand = 2
  ) +
  geom_text(aes(label = lab), vjust = -0.6, family = sans, fontface = "bold",
            size = 5.4, colour = ink) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.16))) +
  coord_cartesian(clip = "off") +
  labs(title = "WORLD DATA CENTRES") +
  theme_card() +
  theme(axis.text.x = element_text(colour = ink_soft, size = 14, margin = margin(t = 4)))

p_growth <- ggplot(growth, aes(add_twh, where)) +
  geom_col(aes(fill = fill), width = 0.6) +
  geom_text(aes(label = lab), hjust = -0.12, family = sans, fontface = "bold",
            size = 5, colour = ink) +
  scale_fill_identity() +
  scale_x_continuous(expand = expansion(mult = c(0, 0.58))) +
  coord_cartesian(clip = "off") +
  labs(title = "WHERE THE EXTRA TWh GO, 2024-2030") +
  theme_card() +
  theme(axis.text.y = element_text(colour = ink_soft, size = 14, hjust = 1,
                                   margin = margin(r = 6)))

p_person <- ggplot(per_person, aes(kwh, who)) +
  geom_col(fill = accent, width = 0.5) +
  geom_point(data = filter(per_person, who == "Africa"), colour = accent, size = 2.4) +
  geom_text(aes(label = lab), hjust = -0.15, family = sans, fontface = "bold",
            size = 5.4, colour = ink) +
  scale_x_continuous(limits = c(0, 960), expand = expansion(0)) +
  coord_cartesian(clip = "off") +
  labs(title = "PER PERSON, 2024") +
  theme_card() +
  theme(axis.text.y = element_text(colour = ink_soft, size = 14, hjust = 1,
                                   margin = margin(r = 6)))

# ---- 4. Compose ------------------------------------------------------
title <- sprintf(
  "Data centres are on course to use <span style='color:%s'>%.1f×</span> the electricity by 2030",
  accent, ratio
)
subtitle <- sprintf(
  "The IEA's Base Case takes them from about 1.5%% of the world's electricity to just under 3%%.<br>The United States and China account for %d%% of the growth. Per person, Africa uses less than 1 kWh.",
  round(100 * us_china)
)
caption <- paste0(
  "<b>Source:</b> IEA, Energy and AI (2025), \"Energy demand from AI\", Base Case. ",
  "* Rest of world is the remainder, computed here.",
  "<br><b>Created by @RProDigest</b> &nbsp;·&nbsp; 26.12.2026"
)

p <- (p_totals | p_growth | p_person) +
  plot_layout(widths = c(0.95, 1.5, 1.1)) +
  plot_annotation(
    title = title, subtitle = subtitle, caption = caption,
    theme = theme(
      plot.background = element_rect(fill = bg, colour = NA),
      plot.title    = element_markdown(family = sans, face = "bold", size = 24,
                                       colour = ink, margin = margin(b = 10)),
      plot.subtitle = element_markdown(family = sans, size = 15, colour = ink_soft,
                                       lineheight = 1.35, margin = margin(b = 22)),
      plot.caption  = element_markdown(family = sans, size = 11, colour = "#6B7684",
                                       hjust = 0, lineheight = 1.35,
                                       margin = margin(t = 18)),
      plot.title.position   = "plot",
      plot.caption.position = "plot",
      plot.margin   = margin(34, 44, 22, 44)
    )
  )

# ---- 5. Export -------------------------------------------------------
# Saves into Plots/ whether you run it from the project folder or from Code/
plots_dir <- if (dir.exists("Plots")) "Plots" else if (dir.exists("../Plots")) "../Plots" else "."
out <- file.path(plots_dir, "data_centre_electricity.png")
# 12 x 6.75 in at 800/3 dpi = 3200 x 1800 px (16:9 for X/Twitter)
ggsave(out, p, width = 12, height = 6.75, dpi = 800 / 3,
       device = ragg::agg_png, bg = bg)
message("Saved: ", normalizePath(out))
