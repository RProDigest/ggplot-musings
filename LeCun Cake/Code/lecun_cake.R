# ------------------------------------------------------------------
# "Count the bits" — Twitter/X visual of Yann LeCun's cake analogy:
# how much information the machine is given per sample in
# reinforcement, supervised and self-supervised learning.
#
# Source slide: "How Much Information is the Machine Given during
# Learning?", Yann LeCun, IAS, 16 October 2019.
#
# Same build as "Why go deep?": every element (cake layers, bars,
# text) is a row in a tibble, drawn by ggplot2 on a 1600 x 900 canvas.
# Output: 16:9 PNG at 2x (3200 x 1800) for crisp rendering on X.
# By @RProdigest
# 23rd December 2026
# ------------------------------------------------------------------

# Make sure \u glyphs (·, →, —, é) render. Windows (R >= 4.2) and macOS
# are already UTF-8, so only switch locale when the session isn't.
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

installed <- systemfonts::system_fonts()$family
sans <- if ("Inter" %in% installed) "Inter" else "sans"
mono <- if ("DejaVu Sans Mono" %in% installed) "DejaVu Sans Mono" else "mono"

W <- 1600; H <- 900
pt <- function(px) px / .pt   # ggplot text size from px (device res = 72)

# ---- 1. Bits per sample, on a log10 axis -------------------------
# The slide gives words, not exact numbers, for RL and self-supervised
# learning. Each range marker spans the decade those words describe:
#   "A few bits for some samples"  -> 1 to 10 bits
#   "10→10,000 bits per sample"    -> 10 to 10,000 bits (as stated)
#   "Millions of bits per sample"  -> 1 to 10 million bits
# The millions apply to images and video frames. One text token from a
# 50,000-token vocabulary is at most log2(50,000), about 16 bits; text
# gets its volume from predicting huge numbers of tokens.
bits <- tribble(
  ~paradigm,                  ~layer,       ~lo,   ~hi,   ~slide,
  "Reinforcement learning",   "the cherry", 1,     1e1,   "A few bits for some samples",
  "Supervised learning",      "the icing",  1e1,   1e4,   "10 → 10,000 bits per sample",
  "Self-supervised learning", "the génoise", 1e6,  1e7,   "Millions of bits per sample"
) |>
  mutate(
    step = row_number(),
    y    = 170 + (step - 1) * 108,
    t    = (step - 1) / (n() - 1),
    fill = colorRampPalette(c("#2E5E59", accent))(101)[round(t * 100) + 1]
  )

# log10(bits) 0..7 mapped onto the panel
ax_x0 <- 700; ax_x1 <- 1500
bx <- function(b) ax_x0 + log10(b) / 7 * (ax_x1 - ax_x0)
bits <- bits |> mutate(x0 = bx(lo), x1 = bx(hi))

ticks <- tibble(
  b   = 10^(0:7),
  lab = c("1", "10", "100", "1K", "10K", "100K", "1M", "10M"),
  x   = bx(b)
)

# ---- 2. The cake: three stacked layers ---------------------------
cake <- tribble(
  ~layer,                      ~w,   ~h,  ~fill,
  "Cherry · RL",               140,  34,  "#2E5E59",
  "Icing · supervised",        300,  34,  "#36988A",
  "Génoise · self-supervised", 460,  92,  accent
) |>
  mutate(
    cx   = 320,
    ymax = 800 - lag(cumsum(rev(h)), default = 0)[rev(row_number())],
    ymin = ymax - h,
    xmin = cx - w / 2,
    xmax = cx + w / 2,
    txt  = if_else(layer == "Génoise · self-supervised", bg, ink)
  )

# ---- 3. Free text blocks -----------------------------------------
sub_txt <- str_wrap(
  "A reward gives the machine a few bits. A label gives it more. Predicting an image or the next video frame gives it millions of bits per sample. One text token from a 50,000-token vocabulary is at most about 16 bits, so text gets its volume from predicting huge numbers of tokens.",
  width = 54
)
big_txt <- str_wrap(
  "of bits per sample when a self-supervised model predicts images or video frames, against 10 to 10,000 for supervised learning and a few bits for some samples in RL.",
  width = 54
)

texts <- tribble(
  ~x,   ~y,  ~label,                                         ~size, ~family, ~face,   ~colour,  ~hjust, ~vjust, ~lh,
  72,   72,  "YANN LECUN  ·  WHY SELF-SUPERVISED LEARNING?", 14,    mono,    "plain", accent,   0,      1,      1,
  72,   104, "Count the bits.\nThe cake is\nself-supervised.", 52,  sans,    "bold",  ink,      0,      1,      1.02,
  72,   300, sub_txt,                                        17,    sans,    "plain", ink_soft, 0,      1,      1.45,
  ax_x0, 100, "INFORMATION GIVEN PER SAMPLE  ·  BITS, LOG SCALE", 13, mono,   "plain", ink_mute, 0,      1,      1,
  72,   532, "THE CAKE",                                     13,    mono,    "plain", ink_mute, 0,      1,      1,
  800,  532, "WHERE THE BITS COME FROM",                     13,    mono,    "plain", ink_mute, 0,      1,      1,
  800,  650, "Millions",                                     72,    sans,    "bold",  accent,   0,      0,      1,
  800,  672, big_txt,                                        17,    sans,    "plain", ink_soft, 0,      1,      1.45,
  72,   858, "Source: Yann LeCun, IAS, 16 Oct 2019 — “How Much Information is the Machine Given during Learning?”", 13, sans, "plain", "#6B7684", 0, 0.5, 1,
  1528, 858, "Created by @RProdigest using the tidyverse metapackage  ·  23.12.2026", 13, sans, "plain", "#8A95A3", 1, 0.5, 1
)

# ---- 4. Compose ----------------------------------------------------
p <- ggplot() +
  # dividers
  annotate("segment", x = 72, xend = 1528, y = 500, yend = 500, colour = rule, linewidth = 0.4) +
  annotate("segment", x = 760, xend = 760, y = 525, yend = 810, colour = rule, linewidth = 0.4) +

  # decade grid and labels
  geom_segment(data = ticks, aes(x = x, xend = x, y = 124, yend = 420),
               colour = rule, linewidth = 0.4) +
  geom_text(data = ticks, aes(x = x, y = 440, label = lab),
            family = mono, size = pt(13), colour = ink_mute) +

  # range markers: a thin line across the range and a dot at each end, so
  # position on the log axis carries the message, not bar length
  geom_segment(data = bits, aes(x = x0, xend = x1, y = y, yend = y, colour = fill),
               linewidth = 1.6, lineend = "round") +
  geom_point(data = bits, aes(x = x0, y = y, fill = fill), shape = 21,
             colour = bg, size = 6, stroke = 1.5) +
  geom_point(data = bits, aes(x = x1, y = y, fill = fill), shape = 21,
             colour = bg, size = 6, stroke = 1.5) +
  geom_text(data = bits, aes(x = ax_x0, y = y - 32, label = paste0(toupper(paradigm), "  ·  ", layer)),
            family = mono, size = pt(13), colour = "#C6CED8", hjust = 0) +
  geom_text(data = bits, aes(x = if_else(step == 3, x0 - 22, x1 + 22), y = y, label = slide,
                             hjust = if_else(step == 3, 1, 0)),
            family = sans, fontface = "bold", size = pt(17), colour = ink) +

  # the cake
  geom_rect(data = cake, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = fill),
            colour = NA) +
  geom_text(data = cake, aes(x = cx, y = (ymin + ymax) / 2, label = layer, colour = txt),
            family = sans, fontface = "bold", size = pt(15)) +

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
out <- file.path(plots_dir, "lecun_cake.png")
agg_png(out, width = W * 2, height = H * 2, res = 72 * 2, background = bg)
print(p)
invisible(dev.off())
message("Saved: ", normalizePath(out))
