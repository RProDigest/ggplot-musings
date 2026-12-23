# ------------------------------------------------------------------
# "ggplot2 4.0: style lives in the theme" — Twitter/X visual on what
# ggplot2 4.0.0 moved into the theme, line by line against 3.5 code.
#
# Same build as the ggsql graphic: every element (code lines, chips,
# text) is a row in a tibble, drawn by ggplot2 on a 1600 x 900 px
# canvas. The inset chart is a real ggplot2 plot that uses the 4.0
# features it describes, so this script needs ggplot2 >= 4.0.0.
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

if (packageVersion("ggplot2") < "4.0.0") {
  stop("This graphic uses ggplot2 4.0 features: install.packages(\"ggplot2\")")
}

# ---- Palette & type ---------------------------------------------
accent   <- "#3DD9C1"   # same accent as "Why go deep?"
bg       <- "#0D1117"
ink      <- "#FFFFFF"
ink_soft <- "#A9B3C1"
ink_mute <- "#7D8896"
rule     <- "#232B36"
chip_lo  <- "#161D26"
code_bg  <- "#121821"
code_ink <- "#C6CED8"
# Okabe-Ito (colour-blind safe); sky blue in place of blue for a dark canvas
okabe    <- c(Adelie = "#56B4E9", Chinstrap = "#E69F00", Gentoo = "#009E73")

installed <- systemfonts::system_fonts()$family
sans <- if ("Inter" %in% installed) "Inter" else "sans"
mono <- if ("DejaVu Sans Mono" %in% installed) "DejaVu Sans Mono" else "mono"

W <- 1600; H <- 900
pt <- function(px) px / .pt   # ggplot text size from px (device res = 72)

# ---- 0. Data: R >= 4.5 ships penguins; older R uses palmerpenguins
if (exists("penguins", where = "package:datasets", inherits = FALSE)) {
  peng <- datasets::penguins
} else {
  peng <- palmerpenguins::penguins |>
    rename(bill_len = bill_length_mm, bill_dep = bill_depth_mm)
}
peng <- peng |> filter(!is.na(bill_len)) |> mutate(species = as.character(species))

# ---- 1. The same styling, 3.5 against 4.0 -------------------------
# Feature names from the tidyverse blog post "ggplot2 4.0.0" (11 Sep 2025)
rows <- tribble(
  ~role,            ~old,                                    ~new,
  "THEME COLOURS",  c("theme(plot.background =",
                      "  element_rect(fill = \"#0D1117\"))"), c("theme_minimal(paper = \"#0D1117\",",
                                                                "  ink = \"white\", accent = \"#3DD9C1\")"),
  "LAYER DEFAULTS", "geom_smooth(colour = \"#3DD9C1\")",     "geom_smooth()  # uses accent",
  "PALETTE",        c("scale_colour_manual(",
                      "  values = okabe)"),                   c("theme(palette.colour.discrete =",
                                                                "  okabe)"),
  "AXIS",           c("theme(axis.text.x = element_text(",
                      "  size = 10))"),                       c("theme_sub_axis_x(",
                                                                "  text = element_text(size = 10))"),
  "LABELS",         c("labs(x = \"Bill length (mm)\",",
                      "  y = \"Bill depth (mm)\")"),          c("labs(dictionary = c(",
                                                                "  bill_len = \"Bill length (mm)\",",
                                                                "  bill_dep = \"Bill depth (mm)\"))")
) |>
  mutate(
    step    = row_number(),
    n_lines = map_int(old, length) |> pmax(map_int(new, length)),
    h       = 21 * n_lines + 20,
    gap     = 9,
    ymin    = 126 + lag(cumsum(h + gap), default = 0),
    ymax    = ymin + h,
    t       = (step - 1) / (n() - 1),
    fill    = colorRampPalette(c("#1F3F3B", accent))(101)[round(t^1.1 * 100) + 1],
    chip_ink = if_else(step >= 4, bg, "#E9EDF2")
  )

# column geometry
x_old0 <- 636;  x_old1 <- 1006    # 3.5 code box
x_chp0 <- 1018; x_chp1 <- 1136    # role chip
x_new0 <- 1148; x_new1 <- 1528    # 4.0 code box
code_px <- 14.5

code_lines <- function(df, col, x0) {
  df |>
    select(step, ymin, lines = all_of(col)) |>
    unnest_longer(lines, values_to = "text", indices_to = "line") |>
    mutate(x = x0 + 16, y = ymin + 20 + (line - 1) * 21)
}
old_lines <- code_lines(rows, "old", x_old0)
new_lines <- code_lines(rows, "new", x_new0)

# ---- 2. The output: a real chart styled the 4.0 way ---------------
inset <- ggplot(peng, aes(x = bill_len, y = bill_dep, colour = species)) +
  geom_point(size = 1.4, alpha = 0.75, stroke = 0) +
  geom_smooth(method = "loess", formula = y ~ x, se = FALSE, linewidth = 0.9) +
  labs(dictionary = c(bill_len = "Bill length (mm)", bill_dep = "Bill depth (mm)"),
       colour = NULL) +
  theme_minimal(base_family = sans, base_size = 11,
                paper = bg, ink = ink_soft, accent = accent) +
  theme(
    palette.colour.discrete = unname(okabe),
    panel.grid.major = element_line(colour = rule, linewidth = 0.3),
    panel.grid.minor = element_blank(),
    legend.position = "top",
    legend.justification = "left",
    legend.margin = margin(0, 0, 0, -6),
    plot.margin = margin(2, 4, 2, 2)
  ) +
  theme(axis.title = element_text(colour = ink_mute, size = 10)) +
  theme_sub_axis(text = element_text(colour = ink_mute, size = 10))

# ---- 3. What else is new (from the release post) -----------------
more <- tribble(
  ~head,                          ~body,
  "S7 under the hood",            "Many S3 objects are now S7 objects.",
  "Theme palettes",               "palette.{aesthetic}.{type} sets scale defaults.",
  "Finer geom styling",           "median.linewidth, whisker.linetype, quantiles.",
  "New stats",                    "stat_manual() and stat_connect()."
) |>
  mutate(y = 588 + (row_number() - 1) * 62)

# ---- 4. Free text blocks -----------------------------------------
sub_txt <- str_wrap(
  "ggplot2 4.0 moves more styling into the theme. Set paper, ink and accent once and every layer follows. Palettes, axis tweaks and labels get shorter too.",
  width = 46
)

texts <- tribble(
  ~x,   ~y,  ~label,                                         ~size, ~family, ~face,   ~colour,  ~hjust, ~vjust, ~lh,
  72,   72,  "TIDYVERSE  ·  GGPLOT2 4.0",                    14,    mono,    "plain", accent,   0,      1,      1,
  72,   104, "ggplot2 4.0:\nstyle lives\nin the theme.",     52,    sans,    "bold",  ink,      0,      1,      1.02,
  72,   300, sub_txt,                                        19,    sans,    "plain", ink_soft, 0,      1,      1.45,
  x_old0, 100, "GGPLOT2 3.5",                                13,    mono,    "plain", ink_mute, 0,      1,      1,
  (x_chp0 + x_chp1) / 2, 100, "ROLE",                       13,    mono,    "plain", ink_mute, 0.5,    1,      1,
  x_new1, 100, "GGPLOT2 4.0",                                13,    mono,    "plain", accent,   1,      1,      1,
  72,   532, "THE CHART  ·  STYLED THE 4.0 WAY",             13,    mono,    "plain", ink_mute, 0,      1,      1,
  604,  532, "WHAT ELSE IS NEW",                             13,    mono,    "plain", ink_mute, 0,      1,      1,
  1170, 532, "ANNOUNCED 11 SEPTEMBER 2025",                   13,    mono,    "plain", ink_mute, 0,      1,      1,
  1170, 676, "4.0",                                          96,    sans,    "bold",  accent,   0,      0,      1,
  1170, 700, str_wrap("The 3.5 lines above still run in 4.0. The 4.0 lines are shorter routes to the same chart. The latest release, 4.0.5, reached CRAN on 3 December 2026.", 44),
                                                             15.5,  sans,    "plain", ink_soft, 0,      1,      1.4,
  72,   858, "Source: tidyverse blog, “ggplot2 4.0.0”, Teun van den Brand (11 Sep 2025)", 13, sans, "plain", "#6B7684", 0, 0.5, 1,
  1528, 858, "Created by @RProdigest using the tidyverse metapackage  ·  23.12.2026", 13, sans, "plain", "#8A95A3", 1, 0.5, 1
)

# ---- 5. Compose ----------------------------------------------------
p <- ggplot() +
  # dividers
  annotate("segment", x = 72, xend = 1528, y = 500, yend = 500, colour = rule, linewidth = 0.4) +
  annotate("segment", x = 572, xend = 572, y = 525, yend = 810, colour = rule, linewidth = 0.4) +
  annotate("segment", x = 1138, xend = 1138, y = 525, yend = 810, colour = rule, linewidth = 0.4) +

  # code boxes: grey marker = 3.5 code, accent marker = the 4.0 way
  geom_rect(data = rows, aes(xmin = x_old0, xmax = x_old1, ymin = ymin, ymax = ymax),
            fill = code_bg, colour = NA) +
  geom_rect(data = rows, aes(xmin = x_old0, xmax = x_old0 + 4, ymin = ymin, ymax = ymax),
            fill = "#3A4656", colour = NA) +
  geom_rect(data = rows, aes(xmin = x_new0, xmax = x_new1, ymin = ymin, ymax = ymax),
            fill = code_bg, colour = NA) +
  geom_rect(data = rows, aes(xmin = x_new0, xmax = x_new0 + 4, ymin = ymin, ymax = ymax),
            fill = accent, colour = NA) +
  # role chips (brighten down the stack, like the abstraction ladder)
  geom_rect(data = rows, aes(xmin = x_chp0, xmax = x_chp1, ymin = ymin, ymax = ymax, fill = fill),
            colour = NA) +
  geom_text(data = rows, aes(x = (x_chp0 + x_chp1) / 2, y = (ymin + ymax) / 2,
                             label = str_replace(role, " ", "\n"), colour = chip_ink),
            family = sans, fontface = "bold", size = pt(12), lineheight = 0.95) +
  # code
  geom_text(data = old_lines, aes(x = x, y = y, label = text),
            family = mono, size = pt(code_px), colour = code_ink, hjust = 0, vjust = 0.5) +
  geom_text(data = new_lines, aes(x = x, y = y, label = text),
            family = mono, size = pt(code_px), colour = ink, hjust = 0, vjust = 0.5) +

  # what else is new
  geom_text(data = more, aes(x = 604, y = y, label = head),
            family = sans, fontface = "bold", size = pt(18), colour = ink, hjust = 0, vjust = 1) +
  geom_text(data = more, aes(x = 604, y = y + 26, label = body),
            family = sans, size = pt(15.5), colour = ink_soft, hjust = 0, vjust = 1) +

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

# ---- 6. Export (1600x900 layout, rendered at 2x) -------------------
# Saves into Plots/ whether you run it from the project folder or from Code/
plots_dir <- if (dir.exists("Plots")) "Plots" else if (dir.exists("../Plots")) "../Plots" else "."
out <- file.path(plots_dir, "ggplot2_4_theme.png")
agg_png(out, width = W * 2, height = H * 2, res = 72 * 2, background = bg)
print(p)
# The inset chart is printed into its own viewport on the same canvas, in
# canvas px, as in the ggsql graphic.
inset_box <- c(x0 = 64, x1 = 540, y0 = 548, y1 = 820)   # px, y measured from the top
print(inset, newpage = FALSE, vp = grid::viewport(
  x = inset_box[["x0"]] / W, y = 1 - inset_box[["y1"]] / H,
  width  = (inset_box[["x1"]] - inset_box[["x0"]]) / W,
  height = (inset_box[["y1"]] - inset_box[["y0"]]) / H,
  just = c("left", "bottom")))
invisible(dev.off())
message("Saved: ", normalizePath(out))
