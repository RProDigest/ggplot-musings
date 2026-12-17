# ------------------------------------------------------------------
# "Custom chips: is it working?": Twitter/X visual (1600 x 900)
# Dark "LeCun lecture" series style, told as a three-step story.
# One colour per side throughout: AMBER = custom chips (Broadcom / ASICs),
# BLUE = NVIDIA / data-center GPUs (colour-blind safe pair). Pure tidyverse on a 1600 x 900 canvas.
# Output: PNG at 2x (3200 x 1800).
#
# Source: graphic from https://www.youtube.com/watch?v=N4swStWG8XQ, quoting
#   Broadcom (Sep 2, 2026): Q3 AI semiconductor revenue $16.7B, +221% YoY
#   NVIDIA   (Aug 26, 2026): Data Center revenue $89.0B, +117% YoY
#   Counterpoint Research (Jan 2026): data-center AI server compute ASIC
#     shipments to cross 15 million in 2028, surpassing data-center GPU
#     shipments (units, not dollars).
# The 2024-2027 line SHAPES are illustrative, as in the source; only the
# 2028 crossing at about 15M units is a published figure.
# Ratios (221/117, 89.0/16.7) are computed here.
#
# By @RProDigest · 12.17.2026
# ------------------------------------------------------------------

if (!l10n_info()$`UTF-8`) {
  for (loc in c("C.UTF-8", "en_US.UTF-8", "en_ZA.UTF-8", "English_United States.utf8")) {
    if (suppressWarnings(Sys.setlocale("LC_CTYPE", loc)) != "") break
  }
}
library(tidyverse)
library(ragg)

# ---- Palette & type -------------------------------------------------
bg       <- "#0D1117"
panel_bg <- "#121821"
card_bg  <- "#161D27"
rule     <- "#232B36"
ink      <- "#FFFFFF"
ink_soft <- "#A9B3C1"
ink_mute <- "#7D8896"
# Colour-blind safe pair (checked with colorspace::deutan/protan/tritan):
# stays distinct under all three CVD types and differs in lightness too.
custom   <- "#F5A524"   # amber: custom chips / Broadcom
gpu      <- "#4C8DF6"   # blue:  NVIDIA / GPUs

installed <- systemfonts::system_fonts()$family
sans <- if ("Inter" %in% installed) "Inter" else "sans"
mono <- if ("JetBrains Mono" %in% installed) "JetBrains Mono" else
        if ("DejaVu Sans Mono" %in% installed) "DejaVu Sans Mono" else "mono"

W <- 1600; H <- 900
pt <- function(px) px / .pt
Y  <- function(top) H - top
txt <- function(x, t, label, px, col = ink, fam = sans, face = "plain", hjust = 0,
                vjust = 0.5, lh = 1.15)
  annotate("text", x = x, y = Y(t), label = label, size = pt(px), colour = col, family = fam,
           fontface = face, hjust = hjust, vjust = vjust, lineheight = lh)

# ---- Data -------------------------------------------------------------------
growth  <- tibble(who = c("Broadcom", "NVIDIA"), sub = c("AI chip sales", "data-center sales"),
                  pct = c(221, 117), rev = c(16.7, 89.0), col = c(custom, gpu))
speed_x <- growth$pct[1] / growth$pct[2]          # 1.89
size_x  <- growth$rev[2] / growth$rev[1]          # 5.3

years  <- 2024:2028
ship <- tibble(year = rep(years, 2),
               kind = rep(c("gpu", "custom"), each = 5),
               # ILLUSTRATIVE shapes; only the 2028 end point (~15M) is published
               m    = c(9.0, 10.8, 12.6, 14.0, 14.9,
                        4.5,  6.2,  8.3, 11.5, 15.3))

# ---- Panel geometry ---------------------------------------------------------------
pt_ <- 200; pb_ <- 612                              # panel top/bottom
P <- list(c(40, 540), c(560, 1040), c(1060, 1560))  # x-ranges of the three steps

step_head <- function(i, kicker, head, col = ink) list(
  annotate("rect", xmin = P[[i]][1], xmax = P[[i]][2], ymin = Y(pb_), ymax = Y(pt_),
           fill = panel_bg, colour = rule, linewidth = 0.5),
  annotate("point", x = P[[i]][1] + 30, y = Y(pt_ + 32), shape = 21, size = 8, colour = ink_soft,
           fill = NA, stroke = 0.7),
  txt(P[[i]][1] + 30, pt_ + 32, as.character(i), 14, ink_soft, hjust = 0.5),
  txt(P[[i]][1] + 54, pt_ + 32, kicker, 12.5, ink_mute, mono),
  txt(P[[i]][1] + 24, pt_ + 70, head, 21, col, face = "bold")
)

# Step 1 bars (growth %)
b1_base <- 560; b1_scale <- 180 / 250              # px per percentage point
g1 <- growth |>
  mutate(xc = c(170, 370), top = b1_base - pct * b1_scale)

# Step 2 bars (revenue $B), horizontal
g2 <- growth |>
  mutate(t = c(330, 450), x0 = 600, x1 = 600 + rev / 89.0 * 300)

# Step 3 line chart
lx <- function(yr) 1120 + (yr - 2024) / 4 * 330
ly <- function(m)  580 - m / 16 * 220
ship <- ship |> mutate(x = lx(year), y = Y(ly(m)), phase = if_else(year <= 2026, "actual", "fcst"))
seg <- ship |> group_by(kind) |> arrange(year) |>
  mutate(xend = lead(x), yend = lead(y), dashed = year >= 2026) |> filter(!is.na(xend))
cross <- ship |> filter(year == 2028, kind == "custom")

# ---- Plot -------------------------------------------------------------------------------
p <- ggplot() +
  coord_cartesian(xlim = c(0, W), ylim = c(0, H), expand = FALSE, clip = "off") +
  theme_void() +
  theme(plot.background = element_rect(fill = bg, colour = NA),
        plot.margin = margin(0, 0, 0, 0)) +

  # Header ------------------------------------------------------------------
  txt(42, 50, "AI Economics  ·  Custom Chips: Is it working?", 15, "#3DD9C1", mono, "bold") +
  txt(42, 100, "NVIDIA's customers are becoming its competitors", 40, ink, face = "bold") +
  annotate("text", x = 42, y = Y(146), hjust = 0, family = sans, size = pt(19), colour = ink_soft,
           label = "Big buyers of GPUs are designing their own chips. Three numbers tell the story so far.") +

  # Legend chips
  annotate("rect", xmin = 1170, xmax = 1186, ymin = Y(108), ymax = Y(92), fill = custom) +
  txt(1196, 100, "custom chips (their own)", 15, custom, face = "bold") +
  annotate("rect", xmin = 1170, xmax = 1186, ymin = Y(140), ymax = Y(124), fill = gpu) +
  txt(1196, 132, "NVIDIA GPUs", 15, gpu, face = "bold") +

  # ================= STEP 1: growth ====================================
  step_head(1, "SALES GROWTH IN A YEAR", "Custom chips grow ~2× faster") +
  annotate("segment", x = 80, xend = 500, y = Y(b1_base), yend = Y(b1_base), colour = ink_mute,
           linewidth = 0.4) +
  annotate("segment", x = 80, xend = 500, y = Y(b1_base - 100 * b1_scale), yend = Y(b1_base - 100 * b1_scale),
           colour = rule, linewidth = 0.4) +
  annotate("segment", x = 80, xend = 500, y = Y(b1_base - 200 * b1_scale), yend = Y(b1_base - 200 * b1_scale),
           colour = rule, linewidth = 0.4) +
  txt(76, c(b1_base - 100 * b1_scale, b1_base - 200 * b1_scale), c("+100%", "+200%"), 11.5, ink_mute,
      mono, hjust = 1) +
  geom_rect(data = g1, aes(xmin = xc - 65, xmax = xc + 65, ymin = Y(b1_base), ymax = Y(top), fill = I(col))) +
  geom_text(data = g1, aes(x = xc, y = Y(top - 20), label = paste0("+", pct, "%"), colour = I(col)),
            family = sans, fontface = "bold", size = pt(30)) +
  geom_text(data = g1, aes(x = xc, y = Y(b1_base + 22), label = who), family = sans,
            fontface = "bold", size = pt(16), colour = ink) +
  geom_text(data = g1, aes(x = xc, y = Y(b1_base + 42), label = sub), family = sans,
            size = pt(13), colour = ink_soft) +
  txt(488, 470, sprintf("%.1f×\nfaster", speed_x), 18, custom, face = "bold", hjust = 0.5, lh = 1.05) +

  # ================= STEP 2: size ====================================
  step_head(2, "QUARTERLY REVENUE, $B", "…but NVIDIA is still ~5× bigger") +
  geom_rect(data = g2, aes(xmin = x0, xmax = x1, ymin = Y(t + 52), ymax = Y(t), fill = I(col))) +
  geom_text(data = g2, aes(x = x0, y = Y(t - 18), label = paste(who, "·", sub)), family = sans,
            fontface = "bold", size = pt(15), colour = ink, hjust = 0) +
  geom_text(data = g2, aes(x = x1 + 12, y = Y(t + 26), label = sprintf("$%.1fB", rev),
                           colour = I(col)),
            family = sans, fontface = "bold", size = pt(26), hjust = 0) +
  txt(600, 552, sprintf("$89.0B ÷ $16.7B ≈ %.1f×. Different quarters and\ndefinitions, so read the size gap as rough.", size_x),
      13, ink_mute, lh = 1.3) +

  # ================= STEP 3: units ====================================
  step_head(3, "CHIPS SHIPPED PER YEAR · FORECAST", "By 2028, custom chips could\nout-ship GPUs") +
  annotate("segment", x = lx(2024), xend = lx(2028), y = Y(580), yend = Y(580), colour = ink_mute,
           linewidth = 0.4) +
  annotate("segment", x = lx(2024), xend = lx(2028) + 10, y = Y(ly(15)), yend = Y(ly(15)),
           colour = rule, linewidth = 0.4, linetype = "22") +
  txt(lx(2024) - 8, ly(15), "15M", 12, ink_mute, mono, hjust = 1) +
  txt(lx(years), 596, as.character(years), 11.5, ink_mute, mono, hjust = 0.5) +
  annotate("rect", xmin = lx(2026), xmax = lx(2028), ymin = Y(580), ymax = Y(ly(16)), fill = "#FFFFFF",
           alpha = 0.03) +
  txt(lx(2027), 566, "forecast", 11.5, ink_mute, mono, hjust = 0.5) +
  geom_segment(data = filter(seg, !dashed), aes(x = x, y = y, xend = xend, yend = yend,
                                                colour = I(if_else(kind == "gpu", gpu, custom))),
               linewidth = 1.4, lineend = "round") +
  geom_segment(data = filter(seg, dashed), aes(x = x, y = y, xend = xend, yend = yend,
                                               colour = I(if_else(kind == "gpu", gpu, custom))),
               linewidth = 1.4, linetype = "22", lineend = "round") +
  annotate("point", x = cross$x, y = cross$y, shape = 21, size = 9, colour = custom, fill = NA,
           stroke = 1.1) +
  txt(lx(2028) + 18, ly(17.6), "custom\nAI chips", 13.5, custom, face = "bold", lh = 1) +
  txt(lx(2028) + 18, ly(12.4), "data-center\nGPUs", 13.5, gpu, face = "bold", lh = 1) +
  annotate("label", x = lx(2024) + 6, y = Y(ly(12.8)), label = "units, not dollars", hjust = 0,
           family = mono, size = pt(11.5), colour = custom, fill = "#2A2214", linewidth = 0.3,
           label.r = unit(3, "pt")) +
  txt(lx(2024) + 4, 566, "shapes illustrative", 11.5, ink_mute, hjust = 0) +

  # ================= Receipts row ====================================
  map(1:3, \(i) {
    q <- c("“Q3 AI semiconductor revenue of $16.7 billion grew 221% year-over-year”",
           "“Data Center revenue of $89.0 billion, up 117% from a year ago”",
           "“global data center AI Server Compute ASIC shipments will cross the 15-million mark in 2028, surpassing data center GPU shipments”")[i]
    src <- c("Broadcom · Sep 2, 2026", "NVIDIA · Aug 26, 2026",
             "Counterpoint Research · Jan 2026 · units, not dollars")[i]
    col <- c(custom, gpu, custom)[i]
    xr <- c(40, 560, 1060)[i]; xw <- c(500, 480, 500)[i]
    list(
      annotate("rect", xmin = xr, xmax = xr + xw, ymin = Y(790), ymax = Y(636), fill = card_bg,
               colour = rule, linewidth = 0.5),
      annotate("rect", xmin = xr, xmax = xr + 4, ymin = Y(790), ymax = Y(636), fill = col),
      txt(xr + 22, 664, paste(strwrap(q, if (i == 3) 58 else 52), collapse = "\n"), 14, ink,
          vjust = 1, lh = 1.3),
      txt(xr + 22, 772, src, 12.5, ink_mute, mono)
    )
  }) +

  # Footer
  annotate("segment", x = 42, xend = W - 42, y = Y(818), yend = Y(818), colour = rule) +
  txt(42, 844, "Source: video graphic “Custom chips · is it working?”, youtube.com/watch?v=N4swStWG8XQ, quoting Broadcom, NVIDIA and Counterpoint Research.",
      12.5, ink_mute) +
  txt(42, 868, "Ratios computed from the quoted figures. Shipment line shapes illustrative; only the 2028 crossing near 15M units is a published forecast.",
      12.5, ink_mute) +
  txt(W - 42, 868, "Created by @RProDigest using the tidyverse · 12.17.2026", 12.5, ink_mute, mono,
      hjust = 1)

# Saves into Plots/ whether you run it from the project folder or from Code/
plots_dir <- if (dir.exists("Plots")) "Plots" else if (dir.exists("../Plots")) "../Plots" else "."
out <- file.path(plots_dir, "custom_chips.png")
agg_png(out, width = W * 2, height = H * 2, res = 144, background = bg)
print(p)
invisible(dev.off())

