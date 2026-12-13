# ------------------------------------------------------------------
# "Why go deep?" — Twitter/X visual from Yann LeCun's lecture
# "Evolution and Uses of CNNs and Why Deep Learning?"
#
# Pure tidyverse: every element (chips, bars, text) is a row in a
# tibble, drawn by ggplot2 on a 1600 x 900 px canvas.
# Output: 16:9 PNG at 2x (3200 x 1800) for crisp rendering on X.
# By @RProdigest
# 13th December 2026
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
accent   <- "#3DD9C1"   # swap for "#F5A524", "#7C9CFF", ... to restyle
bg       <- "#0D1117"
ink      <- "#FFFFFF"
ink_soft <- "#A9B3C1"
ink_mute <- "#7D8896"
rule     <- "#232B36"
chip_lo  <- "#161D26"   # least abstract chip fill

# Use Inter / DejaVu Sans Mono when installed, otherwise fall back to the
# system defaults so the script still runs on any machine.
installed <- systemfonts::system_fonts()$family
sans <- if ("Inter" %in% installed) "Inter" else "sans"
mono <- if ("DejaVu Sans Mono" %in% installed) "DejaVu Sans Mono" else "mono"

W <- 1600; H <- 900
pt <- function(px) px / .pt   # ggplot text size from px (device res = 72)

# ---- 1. The compositional hierarchy (from the lecture) -----------
hierarchy <- tribble(
  ~modality, ~levels,
  "IMAGES",  c("Pixels", "Edges", "Textons", "Motifs", "Parts", "Object"),
  "TEXT",    c("Characters", "Words", "Word groups", "Clauses", "Sentences", "Story"),
  "SPEECH",  c("Samples", "Bands", "Sounds", "Phones", "Phonemes", "Words", "Sentences")
) |>
  mutate(row = row_number(), label_y = 120 + (row - 1) * 115) |>
  unnest_longer(levels, values_to = "level", indices_to = "step") |>
  group_by(modality) |>
  mutate(
    n      = n(),
    gap    = 8,
    x_min_panel = 636, x_max_panel = 1528,
    chip_w = (x_max_panel - x_min_panel - gap * (n - 1)) / n,
    xmin   = x_min_panel + (step - 1) * (chip_w + gap),
    xmax   = xmin + chip_w,
    ymin   = label_y + 16,
    ymax   = ymin + 52,
    # fill ramps from dark to accent as abstraction increases
    t      = (step - 1) / (n - 1),
    fill   = colorRampPalette(c(chip_lo, accent))(101)[round(t^1.3 * 100) + 1],
    text_col = if_else(step == n, bg, "#E9EDF2"),
    face     = if_else(step >= n - 1, "bold", "plain")
  ) |>
  ungroup()

row_labels <- hierarchy |> distinct(modality, label_y)

# ---- 2. Depth over time ------------------------------------------
depth <- tribble(
  ~net,      ~layers,
  "LeNet",   7,
  "AlexNet", 12,
  "VGG",     19,
  "ResNet",  50
) |>
  mutate(
    y    = 580 + (row_number() - 1) * 38,
    x0   = 172,
    x1   = x0 + layers * 10,
    fill = colorRampPalette(c("#2E5E59", accent))(n())
  )

# ---- 3. Free text blocks -----------------------------------------
sub_txt <- str_wrap(
  "Combinations of objects at one layer form the objects at the next. Stack layers, let the network learn the combinations, and you get a hierarchy of features of increasing abstraction.",
  width = 50
)
alex_txt <- str_wrap(
  "AlexNet's top-5 error on ImageNet (1.3M images, trained on GPUs) vs the best competing system. By 2016, most accepted CV papers used CNNs.",
  width = 60
)

texts <- tribble(
  ~x,   ~y,  ~label,                                    ~size, ~family, ~face,   ~colour,  ~hjust, ~vjust, ~lh,
  72,   72,  "YANN LECUN  ·  WHY DEEP LEARNING?",  14,    mono,    "plain", accent,   0,      1,      1,
  72,   104, "Why go deep?\nBecause the world\nis compositional.", 52, sans, "bold", ink, 0,  1,      1.02,
  72,   300, sub_txt,                                   20,    sans,    "plain", ink_soft, 0,      1,      1.45,
  636,  72,  "RAW SIGNAL",                              13,    mono,    "plain", ink_mute, 0,      1,      1,
  1082, 72,  "INCREASING ABSTRACTION →",           13,    mono,    "plain", ink_mute, 0.5,    1,      1,
  1528, 72,  "MEANING",                                 13,    mono,    "plain", ink_mute, 1,      1,      1,
  72,   532, "NETWORKS KEEP GETTING DEEPER  ·  LAYERS", 13, mono,  "plain", ink_mute, 0,      1,      1,
  1000, 532, "2012  ·  THE MOMENT CV WAS CONVINCED", 13,  mono,    "plain", ink_mute, 0,      1,      1,
  1000, 640, "16.4%",                                   72,    sans,    "bold",  accent,   0,      0,      1,
  1250, 632, "vs 25.8%",                                28,    sans,    "plain", ink_mute, 0,      0,      1,
  1000, 662, alex_txt,                                  17,    sans,    "plain", ink_soft, 0,      1,      1.45,
  72,   858, "Source: Yann LeCun lecture — “Evolution and Uses of CNNs and Why Deep Learning?”", 13, sans, "plain", "#6B7684", 0, 0.5, 1,
  1528, 858, "Created by @RProdigest using the tidyverse metapackage  ·  13.12.2026", 13, sans, "plain", "#8A95A3", 1, 0.5, 1
)

# ---- 4. Compose ----------------------------------------------------
p <- ggplot() +
  # dividers
  annotate("segment", x = 72, xend = 1528, y = 500, yend = 500, colour = rule, linewidth = 0.4) +
  annotate("segment", x = 968, xend = 968, y = 525, yend = 720, colour = rule, linewidth = 0.4) +

  # hierarchy chips
  geom_rect(data = hierarchy,
            aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = fill),
            colour = NA) +
  geom_text(data = hierarchy,
            aes(x = (xmin + xmax) / 2, y = (ymin + ymax) / 2, label = level,
                colour = text_col, fontface = face),
            family = sans, size = pt(16)) +
  geom_text(data = row_labels,
            aes(x = 636, y = label_y, label = modality),
            family = mono, size = pt(13), colour = "#C6CED8", hjust = 0, vjust = 0.5) +

  # depth bars
  geom_rect(data = depth,
            aes(xmin = x0, xmax = x1, ymin = y - 10, ymax = y + 10, fill = fill)) +
  geom_text(data = depth, aes(x = 72, y = y, label = net),
            family = sans, size = pt(16), colour = "#C6CED8", hjust = 0) +
  geom_text(data = depth, aes(x = x1 + 14, y = y, label = layers),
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
out <- file.path(plots_dir, "why_go_deep_lecun.png")
agg_png(out, width = W * 2, height = H * 2, res = 72 * 2, background = bg)
print(p)
invisible(dev.off())
message("Saved: ", normalizePath(out))
