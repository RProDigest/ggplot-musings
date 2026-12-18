# ------------------------------------------------------------------
# "SQL, meet the grammar of graphics" — Twitter/X visual on ggsql
# (Posit's grammar of graphics for SQL, https://ggsql.org)
#
# Same build as "Why go deep?": every element (code lines, chips,
# text) is a row in a tibble, drawn by ggplot2 on a 1600 x 900 px
# canvas. The inset chart is a real ggplot2 plot of the penguins data.
# Output: 16:9 PNG at 2x (3200 x 1800) for crisp rendering on X.
# By @RProdigest
# 18th December 2026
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
code_bg  <- "#121821"
sql_ink  <- "#C6CED8"   # plain SQL you already know
# Okabe-Ito (colour-blind safe); sky blue in place of blue for a dark canvas
okabe    <- c(Adelie = "#56B4E9", Chinstrap = "#E69F00", Gentoo = "#009E73")

installed <- systemfonts::system_fonts()$family
sans <- if ("Inter" %in% installed) "Inter" else "sans"
mono <- if ("DejaVu Sans Mono" %in% installed) "DejaVu Sans Mono" else "mono"

W <- 1600; H <- 900
pt <- function(px) px / .pt   # ggplot text size from px (device res = 72)
char_w <- function(px) px * 0.602   # DejaVu Sans Mono advance width

# ---- 0. Data: R >= 4.5 ships penguins with the same column names as
#         ggsql's built-in ggsql:penguins; older R uses palmerpenguins.
if (exists("penguins", where = "package:datasets", inherits = FALSE)) {
  peng <- datasets::penguins
} else {
  peng <- palmerpenguins::penguins |>
    rename(bill_len = bill_length_mm, bill_dep = bill_depth_mm)
}
peng <- peng |> filter(!is.na(bill_len)) |> mutate(species = as.character(species))

# ---- 1. The query, clause by clause, with its ggplot2 twin -------
# kind: "sql" = plain SQL you already write, "gg" = ggsql's new clauses
rows <- tribble(
  ~layer,       ~kind, ~ggsql,                                          ~ggplot2,
  "DATA",       "sql", c("SELECT species, bill_len, bill_dep",
                         "FROM ggsql:penguins",
                         "WHERE bill_len IS NOT NULL"),                 c("penguins |>",
                                                                          "  filter(!is.na(bill_len)) |>"),
  "AESTHETICS", "gg",  c("VISUALISE bill_len AS x,",
                         "  bill_dep AS y, species AS color"),          c("ggplot(aes(x = bill_len,",
                                                                          "  y = bill_dep, colour = species)) +"),
  "GEOM",       "gg",  "DRAW point",                                    "geom_point() +",
  "STAT",       "gg",  "DRAW smooth",                                   "geom_smooth() +",
  "LABELS",     "gg",  "TITLE main => 'Bigger bills, by species'",      "labs(title = \"Bigger bills, by species\")"
) |>
  mutate(
    step    = row_number(),
    n_lines = map_int(ggsql, length) |> pmax(map_int(ggplot2, length)),
    h       = 22 * n_lines + 20,
    gap     = 10,
    ymin    = 150 + lag(cumsum(h + gap), default = 0),
    ymax    = ymin + h,
    t       = (step - 1) / (n() - 1),
    fill    = colorRampPalette(c("#1F3F3B", accent))(101)[round(t^1.1 * 100) + 1],
    chip_ink = if_else(step >= 4, bg, "#E9EDF2")
  )

# column geometry
x_sql0 <- 636;  x_sql1 <- 1006    # ggsql code box
x_chp0 <- 1018; x_chp1 <- 1136    # grammar chip
x_gg0  <- 1148; x_gg1  <- 1528    # ggplot2 code box
code_px <- 14.5

code_lines <- function(df, col, x0) {
  df |>
    select(step, kind, ymin, lines = all_of(col)) |>
    unnest_longer(lines, values_to = "text", indices_to = "line") |>
    mutate(x = x0 + 16, y = ymin + 21 + (line - 1) * 22)
}

# ggsql side: colour the leading keyword (accent for the new clauses)
sql_lines <- code_lines(rows, "ggsql", x_sql0) |>
  mutate(
    kw   = str_extract(text, "^[A-Z]+(?= )"),
    rest = if_else(is.na(kw), text, str_remove(text, "^[A-Z]+")),
    kw_col = if_else(kind == "gg", accent, "#7FA7D9"),
    rest_x = x + if_else(is.na(kw), 0, char_w(code_px) * nchar(kw))
  )
gg_lines <- code_lines(rows, "ggplot2", x_gg0)

# ---- 2. The output: a real ggplot2 chart of the same grammar -----
inset <- ggplot(peng, aes(x = bill_len, y = bill_dep, colour = species)) +
  geom_point(size = 1.4, alpha = 0.75, stroke = 0) +
  geom_smooth(method = "loess", formula = y ~ x, se = FALSE, linewidth = 0.9) +
  scale_colour_manual(values = okabe) +
  scale_x_continuous(breaks = c(40, 50, 60)) +
  labs(x = "Bill length (mm)", y = "Bill depth (mm)", colour = NULL) +
  theme_minimal(base_family = sans, base_size = 11) +
  theme(
    plot.background  = element_rect(fill = bg, colour = NA),
    panel.background = element_rect(fill = bg, colour = NA),
    panel.grid.major = element_line(colour = rule, linewidth = 0.3),
    panel.grid.minor = element_blank(),
    axis.text  = element_text(colour = ink_mute, size = 10),
    axis.title = element_text(colour = ink_mute, size = 10),
    legend.position = "top",
    legend.justification = "left",
    legend.text = element_text(colour = sql_ink, size = 10.5),
    legend.margin = margin(0, 0, 0, -6),
    plot.margin = margin(2, 4, 2, 2)
  )

# grob of the inset, drawn onto the canvas at export (see step 6)
pdf(NULL); inset_grob <- suppressWarnings(ggplotGrob(inset)); invisible(dev.off())

# ---- 3. Why it matters (claims as stated on ggsql.org) ------------
why <- tribble(
  ~head,                               ~body,
  "Runs in your database",             "Only the data the chart needs comes back.",
  "No R or Python runtime",            "It is SQL plus a few visualisation clauses.",
  "Built for humans and AI",           "Easy for agents to write, easy for you to check.",
  "Works where you already work",      "Positron, Quarto, Jupyter and VS Code."
) |>
  mutate(y = 588 + (row_number() - 1) * 62)

clauses <- tibble(clause = c("VISUALISE", "DRAW", "PLACE", "SCALE", "FACET", "PROJECT", "TITLE")) |>
  mutate(
    w    = char_w(13) * nchar(clause) + 22,
    row  = if_else(row_number() <= 4, 1, 2),
  ) |>
  group_by(row) |>
  mutate(xmin = 1170 + lag(cumsum(w + 8), default = 0), xmax = xmin + w) |>
  ungroup() |>
  mutate(ymin = 690 + (row - 1) * 40, ymax = ymin + 30,
         fill = if_else(clause %in% c("VISUALISE", "DRAW", "TITLE"), accent, chip_lo),
         txt  = if_else(clause %in% c("VISUALISE", "DRAW", "TITLE"), bg, sql_ink))

# ---- 4. Free text blocks -----------------------------------------
sub_txt <- str_wrap(
  "ggsql adds grammar-of-graphics clauses to an ordinary SQL query: map columns to aesthetics, then draw layers. Every clause has a twin in ggplot2, so the grammar you learn here carries straight into the tidyverse.",
  width = 46
)

texts <- tribble(
  ~x,   ~y,  ~label,                                         ~size, ~family, ~face,   ~colour,  ~hjust, ~vjust, ~lh,
  72,   72,  "POSIT  ·  GGSQL  ·  NOW IN BETA",               14,    mono,    "plain", accent,   0,      1,      1,
  72,   104, "SQL, meet the\ngrammar of\ngraphics.",          52,    sans,    "bold",  ink,      0,      1,      1.02,
  72,   300, sub_txt,                                         19,    sans,    "plain", ink_soft, 0,      1,      1.45,
  x_sql0, 110, "GGSQL",                                       13,    mono,    "plain", ink_mute, 0,      1,      1,
  (x_chp0 + x_chp1) / 2, 110, "GRAMMAR",                     13,    mono,    "plain", ink_mute, 0.5,    1,      1,
  x_gg1, 110, "GGPLOT2  ·  TIDYVERSE",                        13,    mono,    "plain", ink_mute, 1,      1,      1,
  72,   532, "THE CHART  ·  SAME GRAMMAR IN GGPLOT2",         13,    mono,    "plain", ink_mute, 0,      1,      1,
  604,  532, "WHY SQL USERS SHOULD CARE",                     13,    mono,    "plain", ink_mute, 0,      1,      1,
  1170, 532, "THE WHOLE VISUAL GRAMMAR",                      13,    mono,    "plain", ink_mute, 0,      1,      1,
  1236, 668, "visualisation clauses in ggsql",                20,    sans,    "plain", ink_soft, 0,      0,      1,
  1170, 776, str_wrap("Learn them once, then use the same layers in ggplot2: geom_*(), scale_*(), facet_*().", 50),
                                                              15.5,  sans,    "plain", ink_soft, 0,      1,      1.4,
  72,   858, "Sources: ggsql.org  ·  Posit open source blog, “ggsql alpha release” (20 Apr 2026)", 13, sans, "plain", "#6B7684", 0, 0.5, 1,
  1528, 858, "Created by @RProdigest using the tidyverse metapackage  ·  18.12.2026", 13, sans, "plain", "#8A95A3", 1, 0.5, 1
)

# ---- 5. Compose ----------------------------------------------------
p <- ggplot() +
  # dividers
  annotate("segment", x = 72, xend = 1528, y = 500, yend = 500, colour = rule, linewidth = 0.4) +
  annotate("segment", x = 572, xend = 572, y = 525, yend = 810, colour = rule, linewidth = 0.4) +
  annotate("segment", x = 1138, xend = 1138, y = 525, yend = 810, colour = rule, linewidth = 0.4) +

  # code boxes, with a marker bar: grey = SQL you know, accent = new ggsql clause
  geom_rect(data = rows, aes(xmin = x_sql0, xmax = x_sql1, ymin = ymin, ymax = ymax),
            fill = code_bg, colour = NA) +
  geom_rect(data = rows, aes(xmin = x_sql0, xmax = x_sql0 + 4, ymin = ymin, ymax = ymax,
                             fill = if_else(kind == "gg", accent, "#3A4656")), colour = NA) +
  geom_rect(data = rows, aes(xmin = x_gg0, xmax = x_gg1, ymin = ymin, ymax = ymax),
            fill = code_bg, colour = NA) +
  # grammar chips (brighten down the stack, like the abstraction ladder)
  geom_rect(data = rows, aes(xmin = x_chp0, xmax = x_chp1, ymin = ymin, ymax = ymax, fill = fill),
            colour = NA) +
  geom_text(data = rows, aes(x = (x_chp0 + x_chp1) / 2, y = (ymin + ymax) / 2, label = layer,
                             colour = chip_ink),
            family = sans, fontface = "bold", size = pt(13)) +
  # ggsql code
  geom_text(data = filter(sql_lines, !is.na(kw)),
            aes(x = x, y = y, label = kw, colour = kw_col),
            family = mono, fontface = "bold", size = pt(code_px), hjust = 0, vjust = 0.5) +
  geom_text(data = sql_lines, aes(x = rest_x, y = y, label = rest),
            family = mono, size = pt(code_px), colour = sql_ink, hjust = 0, vjust = 0.5) +
  # ggplot2 code
  geom_text(data = gg_lines, aes(x = x, y = y, label = text),
            family = mono, size = pt(code_px), colour = sql_ink, hjust = 0, vjust = 0.5) +

  # why it matters
  geom_text(data = why, aes(x = 604, y = y, label = head),
            family = sans, fontface = "bold", size = pt(18), colour = ink, hjust = 0, vjust = 1) +
  geom_text(data = why, aes(x = 604, y = y + 26, label = body),
            family = sans, size = pt(15.5), colour = ink_soft, hjust = 0, vjust = 1) +

  # the 7 clauses
  annotate("text", x = 1170, y = 676, label = "7", family = sans, fontface = "bold",
           size = pt(96), colour = accent, hjust = 0, vjust = 0) +
  geom_rect(data = clauses, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = fill),
            colour = NA) +
  geom_text(data = clauses, aes(x = (xmin + xmax) / 2, y = (ymin + ymax) / 2, label = clause, colour = txt),
            family = mono, fontface = "bold", size = pt(13)) +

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
out <- file.path(plots_dir, "ggsql_grammar.png")
agg_png(out, width = W * 2, height = H * 2, res = 72 * 2, background = bg)
print(p)
# The inset chart is drawn straight onto the canvas with grid, in canvas px.
# (annotation_custom() inside a scale_y_reverse() plot lands off-canvas in
# recent ggplot2 versions, which is why the chart went missing.)
inset_box <- c(x0 = 64, x1 = 540, y0 = 548, y1 = 820)   # px, y measured from the top
grid::pushViewport(grid::viewport(
  x = inset_box[["x0"]] / W, y = 1 - inset_box[["y1"]] / H,
  width  = (inset_box[["x1"]] - inset_box[["x0"]]) / W,
  height = (inset_box[["y1"]] - inset_box[["y0"]]) / H,
  just = c("left", "bottom")))
grid::grid.draw(inset_grob)
grid::popViewport()
invisible(dev.off())
message("Saved: ", normalizePath(out))
