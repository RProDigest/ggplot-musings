# ------------------------------------------------------------------
# "Attention is a soft lookup" — Twitter/X visual summarising
# Alfredo Canziani's NYU Deep Learning (Spring 2020) notes,
# Week 12.3 "Attention and the Transformer":
# https://atcold.github.io/NYU-DLSP20/en/week12/12-3/
#
# Pure tidyverse: the three attention maps and the positional-encoding
# map are REAL computations from the formulas in the notes
# (a = [soft](arg)max_beta(K^T q), beta = 1/sqrt(d), sin/cos encodings);
# everything else is a row in a tibble drawn by ggplot2 on a
# 1600 x 900 px canvas. Output: 16:9 PNG at 2x (3200 x 1800).
# By @RProdigest
# 15th December 2026
# ------------------------------------------------------------------

# Make sure \u glyphs render. Windows (R >= 4.2) and macOS are already
# UTF-8, so only switch locale when the session isn't.

if (!l10n_info()$`UTF-8`) {
  for (loc in c("C.UTF-8", "en_US.UTF-8", "en_ZA.UTF-8", "English_United States.utf8")) {
    if (suppressWarnings(Sys.setlocale("LC_CTYPE", loc)) != "") break
  }
}
library(tidyverse)
library(ragg)   # high-quality PNG device with system-font support

# ---- Palette & type ---------------------------------------------
accent   <- "#3DD9C1"
warm     <- "#F5A524"   # negative values in the positional encoding
bg       <- "#0D1117"
ink      <- "#FFFFFF"
ink_soft <- "#A9B3C1"
ink_mute <- "#7D8896"
rule     <- "#232B36"
panel_bg <- "#121821"

installed <- systemfonts::system_fonts()$family
sans <- if ("Inter" %in% installed) "Inter" else "sans"
mono <- if ("DejaVu Sans Mono" %in% installed) "DejaVu Sans Mono" else "mono"

W <- 1600; H <- 900
pt <- function(px) px / .pt   # ggplot text size from px (device res = 72)
ramp <- \(cols) colorRampPalette(cols)(101)

# ---- 1. Attention maps: a = [soft](arg)max_beta(K^T q) -------------
set.seed(12)
t_len <- 8; d <- 16
X <- matrix(rnorm(d * t_len), d, t_len)               # a set of t inputs, X in R^{d x t}
softargmax <- \(s, beta) { e <- exp(beta * (s - max(s))); e / sum(e) }

attention <- function(Wq, Wk, mode) {
  Q <- Wq %*% X; K <- Wk %*% X                        # q = W_q x, k = W_k x
  map(seq_len(t_len), \(j) {
    s <- drop(t(K) %*% Q[, j])                         # scores of query j vs every key
    a <- if (mode == "hard") as.numeric(seq_along(s) == which.max(s))
         else softargmax(s, beta = 1 / sqrt(d))        # beta = 1/sqrt(d)
    tibble(query = j, key = seq_len(t_len), a = a)
  }) |> list_rbind()
}
Wq1 <- matrix(rnorm(d * d), d) / sqrt(d); Wk1 <- matrix(rnorm(d * d), d) / sqrt(d)
Wq2 <- matrix(rnorm(d * d), d) / sqrt(d); Wk2 <- matrix(rnorm(d * d), d) / sqrt(d)

maps <- list(
  "HARD  ·  argmax"            = attention(Wq1, Wk1, "hard"),
  "SOFT  ·  head 1"            = attention(Wq1, Wk1, "soft"),
  "SOFT  ·  head 2"            = attention(Wq2, Wk2, "soft")
) |>
  imap(\(m, nm) m |> mutate(panel = nm)) |>
  list_rbind() |>
  mutate(panel = fct_inorder(panel))

map_size <- 216; map_gap <- 90; map_x0 <- 640; map_y0 <- 128
cell <- map_size / t_len
heat_cols <- ramp(c(panel_bg, "#1B4C46", accent))

panels <- tibble(panel = levels(maps$panel)) |>
  mutate(panel = fct_inorder(panel), i = row_number(),
         xmin = map_x0 + (i - 1) * (map_size + map_gap), ymin = map_y0,
         caption = c("one-hot columns: ‖a‖₀ = 1",
                     "each column sums to 1: ‖a‖₁ = 1",
                     "own Wⁱ, Wₖ per head: new pattern"))
panels$caption[3] <- "own W_q, W_k per head:\na different pattern"

tiles <- maps |>
  left_join(panels |> select(panel, xmin, ymin), by = "panel") |>
  group_by(panel) |>
  mutate(fill = heat_cols[round(a / max(a) * 100) + 1]) |>
  ungroup() |>
  # Canziani's column convention: each query's a_i is a COLUMN of A, so H = V A
  mutate(x0 = xmin + (query - 1) * cell, y0 = ymin + (key - 1) * cell)

# ---- 2. The encoder module (boxes + residual bypasses) ------------
enc <- tribble(
  ~key,   ~name,             ~sub,
  "x",    "x₁ … xₜ", "a set of inputs",
  "att",  "Self-attention",  "q, k, v all from x",
  "an1",  "Add, Norm",       "residual + layer norm",
  "conv", "1D-conv",         "two dense layers",
  "an2",  "Add, Norm",       "residual + layer norm",
  "h",    "hᴇⁿᶜ", "hidden set"
) |>
  mutate(i = row_number(), bw = 126, gap = 22,
         xmin = 72 + (i - 1) * (bw + gap), xmax = xmin + bw,
         ymin = 560, ymax = 618,
         fill = if_else(key == "att", accent, "#1B2430"),
         text_col = if_else(key == "att", bg, ink),
         sub_col  = if_else(key == "att", "#0D3B36", ink_mute))
enc$name[6] <- "h (Enc)"

flow   <- enc |> filter(i < n()) |> transmute(x = xmax + 3, xend = xmax + gap - 3, y = 589)
bypass <- tribble(
  ~from, ~to,
  "x",   "an1",
  "an1", "an2"
) |>
  mutate(x1 = enc$xmax[match(from, enc$key)] + 11,
         x2 = (enc$xmin[match(to, enc$key)] + enc$xmax[match(to, enc$key)]) / 2,
         ylev = 542)

# ---- 3. Positional encoding: E(p, 2i) = sin, E(p, 2i+1) = cos ------
pe_d <- 32; pe_p <- 64
pe <- expand_grid(p = 0:(pe_p - 1), j = 0:(pe_d - 1)) |>
  mutate(i = j %/% 2,
         e = if_else(j %% 2 == 0, sin(p / 10000^(2 * i / pe_d)), cos(p / 10000^(2 * i / pe_d))))
pe_x0 <- 1000; pe_y0 <- 556; pe_w <- 528; pe_h <- 168
div_cols <- ramp(c(warm, panel_bg, accent))
pe_tiles <- pe |>
  mutate(x0 = pe_x0 + p * pe_w / pe_p, y0 = pe_y0 + j * pe_h / pe_d,
         fill = div_cols[round((e + 1) / 2 * 100) + 1])

# ---- 4. Free text blocks -----------------------------------------
sub_txt <- str_wrap(
  "Transformers are built from attention modules: mappings between sets, not sequences. A query is compared with every key, and the hidden state is the values mixed by those scores.",
  width = 50
)
cross_txt <- str_wrap(
  "Decoder: the same blocks plus cross-attention, where the query comes from the target yᵢ and the keys and values from h (Enc).",
  width = 104
)
pe_txt <- str_wrap("Attention ignores order, so sin/cos encodings are added to the inputs: each position gets its own pattern.", width = 62)

texts <- tribble(
  ~x,   ~y,  ~label,                                                    ~size, ~family, ~face,   ~colour,  ~hjust, ~vjust, ~lh,
  72,   72,  "ALFREDO CANZIANI  ·  ATTENTION & THE TRANSFORMER",  14,    mono,    "plain", accent,   0,      1,      1,
  72,   104, "Attention is a\nsoft lookup:\nask every key.",           52,    sans,    "bold",  ink,      0,      1,      1.02,
  72,   296, sub_txt,                                                   17,    sans,    "plain", ink_soft, 0,      1,      1.45,
  640,  72,  "ATTENTION MATRIX A  ·  8 KEYS (ROWS) × 8 QUERIES (COLUMNS)", 13, mono, "plain", ink_mute, 0, 1,    1,
  640,  408, "a = [soft](arg)maxβ(Kᵀq)    h = V a    H = V A    β = 1/√d", 17, mono, "plain", ink, 0, 1, 1,
  72,   500, "THE ENCODER MODULE",                                      13,    mono,    "plain", ink_mute, 0,      1,      1,
  72,   660, cross_txt,                                                 15,    sans,    "plain", ink_soft, 0,      1,      1.45,
  1000, 500, "POSITIONAL ENCODING  ·  64 POSITIONS × 32 DIMS",  13,  mono,    "plain", ink_mute, 0,      1,      1,
  1000, 762, pe_txt,                                                    15,    sans,    "plain", ink_soft, 0,      1,      1.45,
  72,   858, "Source: Alfredo Canziani — NYU Deep Learning (Spring 2020), Week 12.3 “Attention and the Transformer”", 13, sans, "plain", "#6B7684", 0, 0.5, 1,
  1528, 858, "Created by @RProdigest using the tidyverse metapackage  ·  15.12.2026", 13, sans, "plain", "#8A95A3", 1, 0.5, 1
)

# ---- 5. Compose ----------------------------------------------------
arrow_head <- arrow(length = unit(5, "pt"), type = "closed")

p <- ggplot() +
  annotate("segment", x = 72, xend = 1528, y = 470, yend = 470, colour = rule, linewidth = 0.4) +
  annotate("segment", x = 960, xend = 960, y = 495, yend = 810, colour = rule, linewidth = 0.4) +

  # attention maps
  geom_rect(data = tiles, aes(xmin = x0, xmax = x0 + cell, ymin = y0, ymax = y0 + cell, fill = fill),
            colour = bg, linewidth = 0.5) +
  geom_text(data = panels, aes(xmin, ymin - 14, label = panel),
            family = mono, size = pt(13), colour = "#C6CED8", hjust = 0) +
  geom_text(data = panels, aes(xmin, ymin + map_size + 16, label = caption),
            family = sans, size = pt(14), colour = ink_soft, hjust = 0, vjust = 1, lineheight = 1.3) +

  # encoder flow
  geom_segment(data = bypass, aes(x = x1, xend = x1, y = 560, yend = ylev), colour = ink_mute, linewidth = 0.5) +
  geom_segment(data = bypass, aes(x = x1, xend = x2, y = ylev, yend = ylev), colour = ink_mute, linewidth = 0.5) +
  geom_segment(data = bypass, aes(x = x2, xend = x2, y = ylev, yend = 557), colour = ink_mute, linewidth = 0.5,
               arrow = arrow_head) +
  annotate("text", x = 228, y = 530, label = "bypass", family = sans, size = pt(12), colour = ink_mute) +
  geom_rect(data = enc, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = fill),
            colour = "#2A3340", linewidth = 0.4) +
  geom_text(data = enc, aes((xmin + xmax) / 2, 582, label = name, colour = text_col),
            family = sans, fontface = "bold", size = pt(15)) +
  geom_text(data = enc, aes((xmin + xmax) / 2, 602, label = sub, colour = sub_col),
            family = sans, size = pt(11.5)) +
  geom_segment(data = flow, aes(x = x, xend = xend, y = y, yend = y),
               colour = ink_mute, linewidth = 0.5, arrow = arrow_head) +

  # positional encoding
  geom_rect(data = pe_tiles, aes(xmin = x0, xmax = x0 + pe_w / pe_p, ymin = y0, ymax = y0 + pe_h / pe_d, fill = fill)) +
  annotate("text", x = pe_x0, y = pe_y0 + pe_h + 14, label = "position p →", family = mono,
           size = pt(12), colour = ink_mute, hjust = 0) +
  annotate("text", x = pe_x0 + pe_w, y = pe_y0 + pe_h + 14, label = "amber −1  ·  teal +1",
           family = mono, size = pt(12), colour = ink_mute, hjust = 1) +

  # free text
  pmap(texts, \(x, y, label, size, family, face, colour, hjust, vjust, lh)
    annotate("text", x = x, y = y, label = label, size = pt(size), family = family,
             fontface = face, colour = colour, hjust = hjust, vjust = vjust, lineheight = lh)) +

  scale_fill_identity() +
  scale_colour_identity() +
  scale_x_continuous(limits = c(0, W), expand = c(0, 0)) +
  scale_y_reverse(limits = c(H, 0), expand = c(0, 0)) +
  coord_cartesian(clip = "off") +
  theme_void() +
  theme(plot.background = element_rect(fill = bg, colour = NA),
        plot.margin = margin(0, 0, 0, 0))

# ---- 6. Export -----------------------------------------------------
plots_dir <- if (dir.exists("Plots")) "Plots" else if (dir.exists("../Plots")) "../Plots" else "."
out <- file.path(plots_dir, "attention_transformer.png")
agg_png(out, width = W * 2, height = H * 2, res = 72 * 2, background = bg)
print(p)
invisible(dev.off())
message("Saved: ", normalizePath(out))
