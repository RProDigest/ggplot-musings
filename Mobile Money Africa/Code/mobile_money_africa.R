# ------------------------------------------------------------------
# "Two-thirds of the world's mobile money moves in Sub-Saharan Africa"
# Twitter/X visual (16:9). Dark style, as in Why go Deep and 5G Coverage.
# ggplot2 extensions: patchwork (two panels, one title), ggfx (glow on
# the Sub-Saharan Africa bar), ggtext (markdown title and caption).
#
# Data: GSMA, State of the Industry Report on Mobile Money 2026
# (figures for 2025). Regional values from the report's regional
# table (p. 11). Global values for 2021-2024 are read from the labels
# of the report's Figure 8 (p. 24), so treat them as approximate.
# Shares are computed here.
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
accent   <- "#3DD9C1"   # same accent as "Why go deep?"
bg       <- "#0D1117"
ink      <- "#FFFFFF"
ink_soft <- "#A9B3C1"
ink_mute <- "#7D8896"
muted    <- "#2E5E59"

installed <- systemfonts::system_fonts()$family
sans <- if ("Inter" %in% installed) "Inter" else "sans"
mono <- if ("DejaVu Sans Mono" %in% installed) "DejaVu Sans Mono" else "mono"

# ---- 1. Mobile money by region, 2025 ------------------------------
# GSMA SOTIR 2026, regional table: transaction value (US$ bn) and
# active 30-day accounts (millions).
regions <- tribble(
  ~region,                        ~value_bn, ~active_m,
  "Sub-Saharan Africa",            1400,      341,
  "South Asia",                     304,      110,
  "East Asia & Pacific",            277,      100,
  "Middle East & North Africa",      62,       17,
  "Latin America & Caribbean",       39,       18,
  "Europe & Central Asia",            9,        6
) |>
  mutate(
    share = value_bn / sum(value_bn),
    focus = region == "Sub-Saharan Africa",
    lab   = if_else(value_bn >= 1000, sprintf("$%.1f tn", value_bn / 1000),
                    sprintf("$%d bn", value_bn)),
    lab_col = if_else(focus, accent, ink_soft),
    region  = fct_reorder(region, value_bn)
  )

ssa <- filter(regions, focus)
ssa_share  <- round(100 * ssa$share)                         # of the six regions' total
ssa_active <- round(100 * ssa$active_m / sum(regions$active_m))
global_active <- 593   # million active 30-day accounts, 2025 (GSMA)

# ---- 2. Global transaction value, 2021-2025 ------------------------
# 2025 is stated in the report ($2.1 tn); 2021-2024 are read from Figure 8.
global <- tribble(
  ~year, ~value_tn,
  2021,  1.1,
  2022,  1.3,
  2023,  1.5,
  2024,  1.7,
  2025,  2.1
) |>
  mutate(fill = if_else(year == 2025, accent, muted),
         lab  = sprintf("$%.1f tn", value_tn))

# ---- 3. Shared theme ------------------------------------------------
theme_card <- function() {
  theme_minimal(base_family = sans, base_size = 15) +
    theme(
      plot.background  = element_rect(fill = bg, colour = NA),
      panel.background = element_rect(fill = bg, colour = NA),
      panel.grid       = element_blank(),
      axis.text        = element_blank(),
      axis.title       = element_blank(),
      plot.title       = element_text(family = mono, size = 12.5, colour = ink_mute,
                                      margin = margin(b = 12)),
      plot.title.position = "plot",
      plot.margin      = margin(6, 10, 6, 10)
    )
}

# ---- 4. Panels -------------------------------------------------------
p_regions <- ggplot(regions, aes(x = value_bn, y = region)) +
  geom_col(data = filter(regions, !focus), fill = muted, width = 0.62) +
  with_outer_glow(
    geom_col(data = filter(regions, focus), fill = accent, width = 0.62),
    colour = accent, sigma = 14, expand = 2
  ) +
  geom_text(aes(label = lab, colour = lab_col), hjust = -0.12,
            family = sans, fontface = "bold", size = 5.4) +
  scale_colour_identity() +
  scale_x_continuous(expand = expansion(mult = c(0, 0.26))) +
  coord_cartesian(clip = "off") +
  labs(title = "TRANSACTION VALUE BY REGION  ·  2025") +
  theme_card() +
  theme(axis.text.y = element_text(colour = ink_soft, size = 14, hjust = 1,
                                   margin = margin(r = 6)))

p_global <- ggplot(global, aes(x = factor(year), y = value_tn)) +
  geom_col(aes(fill = fill), width = 0.62) +
  geom_text(aes(label = lab), vjust = -0.6, family = sans, fontface = "bold",
            size = 4.6, colour = ink) +
  scale_fill_identity() +
  scale_y_continuous(expand = expansion(mult = c(0, 0.18))) +
  coord_cartesian(clip = "off") +
  labs(title = "WORLD  ·  US$ TRILLION") +
  theme_card() +
  theme(axis.text.x = element_text(colour = ink_soft, size = 13,
                                   margin = margin(t = 4)))

# ---- 5. Compose ------------------------------------------------------
title <- sprintf(
  "<span style='color:%s'>%d%%</span> of the world's mobile money moves in Sub-Saharan Africa",
  accent, ssa_share
)
subtitle <- sprintf(
  "Mobile money wallets carried more than $2 trillion in 2025, and $1.4 trillion of it was in Sub-Saharan Africa.<br>The region also holds %d%% of the world's %d million accounts used in the last 30 days.",
  ssa_active, global_active
)
caption <- paste0(
  "<b>Source:</b> GSMA, State of the Industry Report on Mobile Money 2026 (2025 data).",
  "<br>Shares computed from the six regional totals; 2021-24 world values read from the report's Figure 8.",
  "<br><b>Created by @RProDigest</b> &nbsp;·&nbsp; 26.12.2026"
)

p <- (p_regions + p_global) +
  plot_layout(widths = c(1.9, 1.1)) +
  plot_annotation(
    title = title, subtitle = subtitle, caption = caption,
    theme = theme(
      plot.background = element_rect(fill = bg, colour = NA),
      plot.title    = element_markdown(family = sans, face = "bold", size = 23.5,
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

# ---- 6. Export -------------------------------------------------------
# Saves into Plots/ whether you run it from the project folder or from Code/
plots_dir <- if (dir.exists("Plots")) "Plots" else if (dir.exists("../Plots")) "../Plots" else "."
out <- file.path(plots_dir, "mobile_money_africa.png")
# 12 x 6.75 in at 800/3 dpi = 3200 x 1800 px (16:9 for X/Twitter)
ggsave(out, p, width = 12, height = 6.75, dpi = 800 / 3,
       device = ragg::agg_png, bg = bg)
message("Saved: ", normalizePath(out))
