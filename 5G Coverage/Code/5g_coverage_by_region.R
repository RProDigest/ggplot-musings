# ------------------------------------------------------------------
# "5G reaches 59% of the world. Africa: 15%." — Twitter/X visual
# from ITU's Measuring digital development: Facts and Figures 2026.
#
# Same build as "Why go deep?": every element (bars, text) is a row
# in a tibble, drawn by ggplot2 on a 1600 x 900 px canvas.
# Output: 16:9 PNG at 2x (3200 x 1800) for crisp rendering on X.
# By @RProdigest
# 23rd December 2026
# ------------------------------------------------------------------

# Make sure \u glyphs (·, →, —) render. Windows (R >= 4.2) and macOS are
# already UTF-8, so only switch locale when the session isn't.
if (!l10n_info()$`UTF-8`) {
  for (loc in c("C.UTF-8", "en_US.UTF-8", "en_ZA.UTF-8", "English_United States.utf8")) {
    if (suppressWarnings(Sys.setlocale("LC_CTYPE", loc)) != "") break
  }
}
library(tidyverse)
library(ragg)   # high-quality PNG device with system-font support

# ---- Palette & type ---------------------------------------------
accent   <- "#3DD9C1"   # same accent as "Why go deep?"
bg       <- "#0D1117"
ink      <- "#FFFFFF"
ink_soft <- "#A9B3C1"
ink_mute <- "#7D8896"
rule     <- "#232B36"
chip_lo  <- "#161D26"
track    <- "#161D26"

installed <- systemfonts::system_fonts()$family
sans <- if ("Inter" %in% installed) "Inter" else "sans"
mono <- if ("DejaVu Sans Mono" %in% installed) "DejaVu Sans Mono" else "mono"

W <- 1600; H <- 900
pt <- function(px) px / .pt   # ggplot text size from px (device res = 72)

# ---- 1. 5G population coverage by ITU region (%) -----------------
# ITU Facts and Figures 2026, "Mobile network coverage" (figures for 2025)
world_5g <- 59

regions <- tribble(
  ~region,        ~cov,
  "Europe",        78,
  "Asia-Pacific",  73,
  "Americas",      68,
  "Arab States",   27,
  "Africa",        15,
  "CIS",           10
) |>
  mutate(
    y     = 150 + (row_number() - 1) * 54,
    x0    = 812,
    x1    = x0 + cov / 100 * (1440 - 812),   # 100% = 628 px
    t     = cov / max(cov),
    fill  = colorRampPalette(c("#2E5E59", accent))(101)[round(t * 100) + 1],
    focus = region == "Africa",
    lab_col  = if_else(focus, accent, "#C6CED8"),
    lab_face = if_else(focus, "bold", "plain")
  )

world_x <- 812 + world_5g / 100 * (1440 - 812)

# ---- 2. 5G population coverage by income group (%) ---------------
income <- tribble(
  ~group,                ~cov,
  "High-income",          86,
  "Low-income",            4
) |>
  mutate(
    y    = 600 + (row_number() - 1) * 50,
    x0   = 250,
    x1   = x0 + cov / 100 * 560,              # 100% = 560 px
    fill = if_else(cov == max(cov), accent, "#2E5E59")
  )

# ---- 3. Free text blocks -----------------------------------------
sub_txt <- str_wrap(
  "5G now covers most people in Europe, Asia-Pacific and the Americas. In the Arab States, Africa and the CIS it reaches fewer than three in ten.",
  width = 46
)
gap_txt <- str_wrap(
  "people, about 3% of the world, have no mobile broadband network at all. Just over half of them live in Africa.",
  width = 46
)

texts <- tribble(
  ~x,   ~y,  ~label,                                         ~size, ~family, ~face,   ~colour,  ~hjust, ~vjust, ~lh,
  72,   72,  "ITU  ·  FACTS AND FIGURES 2026",               14,    mono,    "plain", accent,   0,      1,      1,
  72,   104, "5G reaches 59%\nof the world.\nAfrica: 15%.",  52,    sans,    "bold",  ink,      0,      1,      1.02,
  72,   300, sub_txt,                                        20,    sans,    "plain", ink_soft, 0,      1,      1.45,
  636,  100, "5G POPULATION COVERAGE BY REGION  ·  2025",    13,    mono,    "plain", ink_mute, 0,      1,      1,
  72,   532, "5G COVERAGE BY INCOME GROUP",                  13,    mono,    "plain", ink_mute, 0,      1,      1,
  1000, 532, "THE GAP UNDER THE GAP",                        13,    mono,    "plain", ink_mute, 0,      1,      1,
  1000, 650, "282M",                                         72,    sans,    "bold",  accent,   0,      0,      1,
  1000, 672, gap_txt,                                        17,    sans,    "plain", ink_soft, 0,      1,      1.45,
  72,   858, "Source: ITU — Measuring digital development: Facts and Figures 2026, “Mobile network coverage”", 13, sans, "plain", "#6B7684", 0, 0.5, 1,
  1528, 858, "Created by @RProdigest using the tidyverse metapackage  ·  23.12.2026", 13, sans, "plain", "#8A95A3", 1, 0.5, 1
)

# ---- 4. Compose ----------------------------------------------------
p <- ggplot() +
  # dividers
  annotate("segment", x = 72, xend = 1528, y = 500, yend = 500, colour = rule, linewidth = 0.4) +
  annotate("segment", x = 968, xend = 968, y = 525, yend = 790, colour = rule, linewidth = 0.4) +

  # region tracks (0-100%) and coverage bars
  geom_rect(data = regions,
            aes(xmin = x0, xmax = 1440, ymin = y - 14, ymax = y + 14),
            fill = track, colour = NA) +
  geom_rect(data = regions,
            aes(xmin = x0, xmax = x1, ymin = y - 14, ymax = y + 14, fill = fill),
            colour = NA) +
  geom_text(data = regions,
            aes(x = 636, y = y, label = region, colour = lab_col, fontface = lab_face),
            family = sans, size = pt(17), hjust = 0) +
  geom_text(data = regions,
            aes(x = x1 + 12, y = y, label = paste0(cov, "%"), colour = lab_col),
            family = sans, fontface = "bold", size = pt(17), hjust = 0) +

  # world average line
  annotate("segment", x = world_x, xend = world_x, y = 124, yend = 444,
           colour = ink_soft, linewidth = 0.5, linetype = "22") +
  annotate("text", x = world_x, y = 462, label = paste0("World ", world_5g, "%"),
           family = mono, size = pt(13), colour = ink_soft, vjust = 0.5) +

  # income bars
  geom_rect(data = income,
            aes(xmin = x0, xmax = x0 + 560, ymin = y - 12, ymax = y + 12),
            fill = track, colour = NA) +
  geom_rect(data = income,
            aes(xmin = x0, xmax = x1, ymin = y - 12, ymax = y + 12, fill = fill),
            colour = NA) +
  geom_text(data = income, aes(x = 72, y = y, label = group),
            family = sans, size = pt(16), colour = "#C6CED8", hjust = 0) +
  geom_text(data = income, aes(x = x1 + 12, y = y, label = paste0(cov, "%")),
            family = sans, fontface = "bold", size = pt(18), colour = ink, hjust = 0) +

  # free text
  pmap(texts, \(x, y, label, size, family, face, colour, hjust, vjust, lh)
    annotate("text", x = x, y = y, label = label, size = pt(size), family = family,
             fontface = face, colour = colour, hjust = hjust, vjust = vjust,
             lineheight = lh)) +

  scale_fill_identity() +
  scale_colour_identity() +
  scale_x_continuous(limits = c(0, W), expand = c(0, 0)) +
  scale_y_reverse(limits = c(H, 0), expand = c(0, 0)) +   # y grows downward, like a canvas
  coord_cartesian(clip = "off") +
  theme_void() +
  theme(plot.background = element_rect(fill = bg, colour = NA),
        plot.margin = margin(0, 0, 0, 0))

# ---- 5. Export (1600x900 layout, rendered at 2x) -------------------
# Saves into Plots/ whether you run it from the project folder or from Code/
plots_dir <- if (dir.exists("Plots")) "Plots" else if (dir.exists("../Plots")) "../Plots" else "."
out <- file.path(plots_dir, "5g_coverage_by_region.png")
agg_png(out, width = W * 2, height = H * 2, res = 72 * 2, background = bg)
print(p)
invisible(dev.off())
message("Saved: ", normalizePath(out))
