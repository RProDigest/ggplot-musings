# ------------------------------------------------------------------
# "Even a perfect receiver needs 22 dB for 5G's top CQI"
# Twitter/X visual (16:9). Light style, as in Toyota Diesel.
# ggplot2 extensions: geomtextpath (Shannon label set along the curve),
# ggforce (marked call-outs on CQI 1 and CQI 15), ggtext (coloured text).
#
# The 15 entries of 5G NR's 4-bit CQI table 2 (256QAM), drawn as a
# staircase under Shannon's limit C/B = log2(1 + SNR). Each step starts
# at the lowest SNR at which Shannon allows that spectral efficiency:
#   SNR_min (dB) = 10 * log10(2^eff - 1)
# Every number in the plot is computed here from the spec's code rates.
#
# Data: 3GPP TS 38.214, Table 5.2.2.1-3 (4-bit CQI Table 2).
#   efficiency = Qm * (code rate x 1024) / 1024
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
library(ggtext)        # markdown/HTML in titles and captions
library(geomtextpath)  # text that follows a path
library(ggforce)       # geom_mark_*() annotations

# ---- Data ------------------------------------------------------------------
# TS 38.214 Table 5.2.2.1-3. CQI 0 is "out of range" and is left out.
cqi <- tribble(
  ~cqi, ~mod,     ~qm, ~rate1024,
   1,   "QPSK",    2,   78,
   2,   "QPSK",    2,  193,
   3,   "QPSK",    2,  449,
   4,   "16QAM",   4,  378,
   5,   "16QAM",   4,  490,
   6,   "16QAM",   4,  616,
   7,   "64QAM",   6,  466,
   8,   "64QAM",   6,  567,
   9,   "64QAM",   6,  666,
  10,   "64QAM",   6,  772,
  11,   "64QAM",   6,  873,
  12,   "256QAM",  8,  711,
  13,   "256QAM",  8,  797,
  14,   "256QAM",  8,  885,
  15,   "256QAM",  8,  948
) |>
  mutate(
    eff      = qm * rate1024 / 1024,            # bits/s/Hz
    snr_min  = 10 * log10(2^eff - 1),            # Shannon minimum, dB
    snr_next = lead(snr_min, default = 32),      # where the next step starts
    mod      = factor(mod, levels = c("QPSK", "16QAM", "64QAM", "256QAM"))
  )

shannon <- tibble(snr = seq(-12, 32, by = 0.05)) |>
  mutate(eff = log2(1 + 10^(snr / 10)), label = "Shannon limit")
# The label rides on the stretch of curve past CQI 15 (22.3 dB), where no
# points or numbers sit, so it can't cover them.
shannon_lab <- filter(shannon, snr >= 24.5, snr <= 31.5)

top <- filter(cqi, cqi == 15)
low <- filter(cqi, cqi == 1)
print(select(cqi, cqi, mod, eff, snr_min), n = Inf)   # check the numbers

# ---- Look ------------------------------------------------------------------
ink   <- "#1B1E21"
gray  <- "#8A8F93"
light <- "#E7EAEC"
bg    <- "#FBFBFA"
mod_cols <- c(QPSK = "#9DBFEA", `16QAM` = "#5E97DD", `64QAM` = "#216ECB",
              `256QAM` = "#0B3D7A")
installed <- systemfonts::system_fonts()$family
font  <- if ("Inter" %in% installed) "Inter" else "sans"

col_txt <- function(x, col) sprintf("<b style='color:%s'>%s</b>", col, x)

title <- sprintf("Even a perfect receiver needs %.0f dB for 5G's top CQI", top$snr_min)
subtitle <- paste0(
  "The 15 steps of NR's 4-bit CQI table 2, placed at the lowest SNR Shannon allows for each.<br>",
  "Steps are coloured by modulation: ",
  col_txt("QPSK", mod_cols["QPSK"]), ", ",
  col_txt("16QAM", mod_cols["16QAM"]), ", ",
  col_txt("64QAM", mod_cols["64QAM"]), " and ",
  col_txt("256QAM", mod_cols["256QAM"]),
  ". Real receivers need more, so every step sits further right in practice."
)
caption <- paste0(
  "<b>Source:</b> 3GPP TS 38.214, Table 5.2.2.1-3 (4-bit CQI table 2); ",
  "efficiency = Q<sub>m</sub> × code rate. Shannon limit C/B = log<sub>2</sub>(1 + SNR)",
  "<br><b>Plotted by @RProDigest</b> &nbsp;·&nbsp; 26.12.2026"
)

calls <- cqi |>
  filter(cqi %in% c(1, 15)) |>
  mutate(
    head = paste0("CQI ", cqi, " · ", mod),
    desc = if_else(cqi == 15,
                   sprintf("%.2f bits/s/Hz needs at least %.1f dB", eff, snr_min),
                   sprintf("%.2f bits/s/Hz works from %.1f dB", eff, snr_min))
  )

# ---- Plot ------------------------------------------------------------------
p <- ggplot() +
  # Shannon's limit, with its label written along the curve (geomtextpath)
  geom_line(data = shannon, aes(snr, eff), colour = ink, linewidth = 0.9) +
  geom_textline(data = shannon_lab, aes(snr, eff, label = label),
                text_only = TRUE, colour = ink, size = 5, family = font,
                fontface = "bold", hjust = 0.5, vjust = -0.5) +
  # the CQI staircase
  geom_segment(data = cqi,
               aes(x = snr_min, xend = snr_next, y = eff, yend = eff, colour = mod),
               linewidth = 2.4, lineend = "butt") +
  geom_point(data = cqi, aes(snr_min, eff, fill = mod),
             shape = 21, colour = "white", size = 4.2, stroke = 1.4) +
  geom_text(data = cqi, aes(snr_min - 0.5, eff + 0.22, label = cqi),
            family = font, size = 3.8, colour = gray, hjust = 1) +
  # call-outs on the first and last steps (ggforce)
  geom_mark_circle(data = calls,
                   aes(snr_min, eff, group = cqi, label = head, description = desc),
                   expand = unit(3.5, "mm"), colour = gray, linewidth = 0.4,
                   label.family = font, label.fontsize = c(13, 11.5),
                   label.colour = c(ink, "#4A4F54"), label.fill = bg,
                   label.buffer = unit(14, "mm"), label.minwidth = unit(48, "mm"),
                   con.colour = gray, con.size = 0.4, con.cap = 0) +
  scale_colour_manual(values = mod_cols, guide = "none") +
  scale_fill_manual(values = mod_cols, guide = "none") +
  scale_x_continuous(limits = c(-12, 32), breaks = seq(-10, 30, 5),
                     labels = \(x) paste0(x, " dB"), expand = expansion(0)) +
  scale_y_continuous(limits = c(0, 11), breaks = seq(0, 10, 2), expand = expansion(0)) +
  coord_cartesian(clip = "off") +
  labs(title = title, subtitle = subtitle, caption = caption,
       x = "Signal-to-noise ratio", y = "Spectral efficiency (bits/s/Hz)") +
  theme_minimal(base_family = font, base_size = 15) +
  theme(
    plot.background  = element_rect(fill = bg, colour = NA),
    panel.background = element_rect(fill = bg, colour = NA),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(colour = "#ECEEF0", linewidth = 0.4),
    axis.text        = element_text(colour = gray, size = 12.5),
    axis.title       = element_text(colour = "#4A4F54", size = 13),
    axis.title.x     = element_text(margin = margin(t = 8)),
    axis.title.y     = element_text(margin = margin(r = 8)),
    plot.title.position   = "plot",
    plot.caption.position = "plot",
    plot.title    = element_markdown(face = "bold", size = 27, colour = ink,
                                     margin = margin(b = 8)),
    plot.subtitle = element_textbox_simple(size = 14.5, colour = "#4A4F54",
                                           lineheight = 1.3, margin = margin(b = 14)),
    plot.caption  = element_markdown(size = 11, colour = gray, hjust = 0,
                                     lineheight = 1.35, margin = margin(t = 16)),
    plot.margin   = margin(30, 40, 22, 30)
  )

# ---- Export ----------------------------------------------------------------
# Saves into Plots/ whether you run it from the project folder or from Code/
plots_dir <- if (dir.exists("Plots")) "Plots" else if (dir.exists("../Plots")) "../Plots" else "."
out <- file.path(plots_dir, "shannon_cqi.png")
# 12 x 6.75 in at 800/3 dpi = 3200 x 1800 px (16:9 for X/Twitter)
ggsave(out, p, width = 12, height = 6.75, dpi = 800 / 3,
       device = ragg::agg_png, bg = bg)
message("Saved: ", normalizePath(out))
