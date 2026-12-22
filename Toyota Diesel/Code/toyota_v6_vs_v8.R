# ------------------------------------------------------------------
# Toyota diesel engines: 3.3L V6 vs 4.5L V8, power and torque
# Twitter/X visual (16:9). Light style; the V6 is blue and the 4.5L V8,
# the baseline, is grey throughout. Pure tidyverse + ggtext.
# Output: PNG at 3200 x 1800.
#
# Source: https://www.youtube.com/watch?v=ml9RhGCtW20
# Figures match Toyota's published ratings:
#   1VD-FTV 4.5L V8: 200 kW / 650 Nm
#   F33A-FTV 3.3L V6: 227 kW / 700 Nm
# Percentage gains (+13.5%, +7.7%) are computed here.
#
# By @RProDigest · 22.12.2026
# ------------------------------------------------------------------

if (!l10n_info()$`UTF-8`) {
  for (loc in c("C.UTF-8", "en_US.UTF-8", "en_ZA.UTF-8", "English_United States.utf8")) {
    if (suppressWarnings(Sys.setlocale("LC_CTYPE", loc)) != "") break
  }
}
library(tidyverse)
library(ggtext)

# ---- Data ------------------------------------------------------------------
# Power and torque as quoted in the source; they match Toyota's published
# ratings (1VD-FTV 4.5L V8: 200 kW / 650 Nm; F33A-FTV 3.3L V6: 227 kW / 700 Nm).
d <- tribble(
  ~metric,  ~unit, ~v8, ~v6,
  "Power",  "kW",  200, 227,
  "Torque", "Nm",  650, 700
) |>
  mutate(
    gain   = 100 * (v6 / v8 - 1),
    metric = factor(metric, levels = c("Torque", "Power")),
    y      = as.numeric(metric),
    lab_v8 = paste(v8, unit),
    lab_v6 = paste(v6, unit),
    lab_gain = sprintf("+%.1f%%", gain)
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

title <- paste0("The smaller ", blue_txt("3.3L V6"),
                " diesel out-muscles Toyota's ", gray_txt("4.5L V8"))
subtitle <- paste0(
  "Two fewer cylinders and 1.2 litres less displacement, yet ",
  "<b style='color:", blue, "'>", d$lab_gain[d$metric == "Power"], " power</b> and ",
  "<b style='color:", blue, "'>", d$lab_gain[d$metric == "Torque"], " torque</b>"
)
caption <- paste0(
  "<b>Source:</b> youtube.com/watch?v=ml9RhGCtW20 &nbsp;·&nbsp; ",
  "Figures match Toyota's published ratings",
  "<br><b>Plotted by @RProDigest</b> &nbsp;·&nbsp; 22.12.2026"
)

# ---- Plot ------------------------------------------------------------------
p <- ggplot(d) +
  # track for each metric
  annotate("segment", x = 0, xend = 15, y = d$y, yend = d$y,
           colour = light, linewidth = 7, lineend = "round") +
  # gain bar from V8 baseline (0%) to V6
  geom_segment(aes(x = 0, xend = gain, y = y, yend = y),
               colour = blue, linewidth = 7, lineend = "round", alpha = .18) +
  geom_segment(aes(x = 0, xend = gain, y = y, yend = y),
               colour = blue, linewidth = 1.1) +
  # V8 baseline marker
  geom_point(aes(x = 0, y = y), shape = 21, fill = bg, colour = gray,
             size = 7, stroke = 2.2) +
  # V6 marker
  geom_point(aes(x = gain, y = y), shape = 21, fill = blue, colour = "white",
             size = 9, stroke = 2.2) +
  # metric names
  geom_text(aes(x = -1.1, y = y, label = metric), hjust = 1,
            family = font, fontface = "bold", size = 6.2, colour = ink) +
  # absolute values
  geom_text(aes(x = 0, y = y + .27, label = lab_v8), family = font,
            size = 4.8, colour = gray) +
  geom_text(aes(x = gain, y = y + .27, label = lab_v6), family = font,
            fontface = "bold", size = 4.8, colour = blue) +
  # gain labels
  geom_text(aes(x = 16.2, y = y, label = lab_gain), hjust = 0,
            family = font, fontface = "bold", size = 7.2, colour = blue) +
  # engine key above the tracks
  annotate("point", x = c(0, 6), y = 2.66, shape = 21, size = c(5, 6),
           stroke = 1.8, colour = c(gray, "white"), fill = c(bg, blue)) +
  annotate("text", x = c(0.55, 6.55), y = 2.66, hjust = 0, family = font,
           size = 4.6, colour = ink,
           label = c("4.5L V8 (baseline)", "3.3L V6")) +
  # header for the gain column
  annotate("text", x = 16.2, y = 2.42, hjust = 0, family = font, size = 4,
           colour = gray, label = "V6 vs V8") +
  scale_x_continuous(limits = c(-5.2, 20), breaks = seq(0, 15, 5),
                     labels = c("V8 baseline", "+5%", "+10%", "+15%"),
                     expand = expansion(0)) +
  scale_y_continuous(limits = c(.6, 2.8), expand = expansion(0)) +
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

# vertical guides drawn under the data
p$layers <- c(
  annotate("segment", x = seq(5, 15, 5), xend = seq(5, 15, 5),
           y = .66, yend = 2.42, colour = "#E2E5E8", linewidth = .4,
           linetype = "22"),
  p$layers
)

# Saves into Plots/ whether you run it from the project folder or from Code/
plots_dir <- if (dir.exists("Plots")) "Plots" else if (dir.exists("../Plots")) "../Plots" else "."
out <- file.path(plots_dir, "toyota_v6_vs_v8.png")
# 12 x 6.75 in at 800/3 dpi = 3200 x 1800 px (16:9 for X/Twitter)
ggsave(out, p, width = 12, height = 6.75, dpi = 800 / 3,
       device = ragg::agg_png, bg = bg)
