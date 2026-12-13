# ------------------------------------------------------------------
# "Classification is geometry" — Twitter/X visual summarising the
# lecture notes "Transformations and motivation" and the notebook
# 02-space_stretching.ipynb (Atcold/pytorch-Deep-Learning).
#
# Pure tidyverse: the four scatter panels are REAL computations on
# the same 1,000 random points (linear map via SVD, tanh, and an
# untrained neural net); everything else is a row in a tibble drawn
# by ggplot2 on a 1600 x 900 px canvas.
# Output: 16:9 PNG at 2x (3200 x 1800) for crisp rendering on X.
# By @RProdigest
# ------------------------------------------------------------------

# Make sure \u glyphs (·, →, —, Σ) render. Windows (R >= 4.2) and macOS
# are already UTF-8, so only switch locale when the session isn't.
if (!l10n_info()$`UTF-8`) {
  for (loc in c("C.UTF-8", "en_US.UTF-8", "en_ZA.UTF-8", "English_United States.utf8")) {
    if (suppressWarnings(Sys.setlocale("LC_CTYPE", loc)) != "") break
  }
}
library(tidyverse)
library(ragg)   # high-quality PNG device with system-font support

# ---- Palette & type ---------------------------------------------
accent   <- "#3DD9C1"   # main highlight
warn     <- "#F5A524"   # used once: translation is NOT linear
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

# helper: 2-D rotation matrix
rot <- function(deg) {
  a <- deg * pi / 180
  matrix(c(cos(a), sin(a), -sin(a), cos(a)), 2)
}

# ---- 1. The same 1,000 points, four transformations ---------------
set.seed(2026)
n_points <- 1000
X <- matrix(rnorm(n_points * 2), ncol = 2)          # like torch.randn(n_points, 2)

# colour each point by its angle so you can follow it through every map
pts <- tibble(id = seq_len(n_points), x = X[, 1], y = X[, 2]) |>
  mutate(col = hcl(h = (atan2(y, x) * 180 / pi) %% 360, c = 55, l = 72))

# (b) linear: W = U diag(s1, s2) V^T, singular values from the notes
W_lin <- rot(35) %*% diag(c(1.540, 0.304)) %*% t(rot(-20))

# (c) non-linear: f(x) = tanh(s * x) with s = 5
s_tanh <- 5

# (d) untrained net: Linear(2, 100) -> tanh -> Linear(100, 2),
#     PyTorch-style uniform init U(-1/sqrt(fan_in), 1/sqrt(fan_in))
n_hidden <- 100
init <- \(fan_in, r, c) matrix(runif(r * c, -1, 1) / sqrt(fan_in), r, c)
W1 <- init(2, 2, n_hidden);        b1 <- init(2, 1, n_hidden)
W2 <- init(n_hidden, n_hidden, 2); b2 <- init(n_hidden, 1, 2)
net <- \(m) (tanh(m %*% W1 + rep(1, nrow(m)) %*% b1) %*% W2) + rep(1, nrow(m)) %*% b2

transformed <- list(
  "01  ORIGINAL"      = X,
  "02  LINEAR (SVD)"  = X %*% t(W_lin),
  "03  NON-LINEAR"    = tanh(s_tanh * X),
  "04  RANDOM NET"    = net(X)
) |>
  imap(\(m, nm) pts |> mutate(panel = nm, tx = m[, 1], ty = m[, 2])) |>
  list_rbind() |>
  mutate(panel = fct_inorder(panel))

# panel boxes on the canvas
panel_size <- 206; panel_gap <- 28; panel_x0 <- 600; panel_y0 <- 120
panels <- tibble(panel = levels(transformed$panel)) |>
  mutate(
    panel = fct_inorder(panel),
    i     = row_number(),
    xmin  = panel_x0 + (i - 1) * (panel_size + panel_gap),
    xmax  = xmin + panel_size,
    ymin  = panel_y0,
    ymax  = ymin + panel_size,
    caption = c(
      "1,000 points drawn\nfrom randn(n, 2)",
      "W = U Σ Vᵀ\ns₁ = 1.540, s₂ = 0.304",
      "tanh(s · x), s = 5\npushed to the square's edge",
      "Linear → tanh → Linear\nuntrained, random weights"
    )
  )

# fit every panel's cloud into its box, keeping the aspect ratio
# (each panel scaled by its own extent; original clipped at 3.5 sd)
transformed <- transformed |>
  group_by(panel) |>
  mutate(
    lim = if_else(panel == "01  ORIGINAL", 3.5, max(abs(c(tx, ty))) * 1.08),
    tx  = pmax(pmin(tx, lim), -lim),
    ty  = pmax(pmin(ty, lim), -lim)
  ) |>
  ungroup() |>
  left_join(panels |> select(panel, xmin, xmax, ymin, ymax), by = "panel") |>
  mutate(
    cx = (xmin + xmax) / 2 + tx / lim * (panel_size / 2 - 10),
    cy = (ymin + ymax) / 2 - ty / lim * (panel_size / 2 - 10)   # canvas y points down
  )

# the [-1, 1] square that tanh cannot leave
tanh_box <- transformed |>
  filter(panel == "03  NON-LINEAR") |>
  distinct(xmin, xmax, ymin, ymax, lim) |>
  mutate(half = 1 / lim * (panel_size / 2 - 10),
         cxm = (xmin + xmax) / 2, cym = (ymin + ymax) / 2)

# ---- 2. Linear building blocks (unit square glyphs) ---------------
square <- tibble(x = c(0, 1, 1, 0), y = c(0, 0, 1, 1))

blocks <- tribble(
  ~name,         ~rule,                 ~M,                                   ~shift,
  "Rotation",    "orthonormal matrix",  rot(30),                              c(0, 0),
  "Scaling",     "diagonal matrix",     diag(c(1.45, 0.55)),                  c(0, 0),
  "Reflection",  "determinant < 0",     diag(c(-1, 1)),                       c(0, 0),
  "Shearing",    "off-diagonal term",   matrix(c(1, 0, 0.7, 1), 2),           c(0, 0),
  "Translation", "affine, not linear",  diag(2),                              c(0.55, 0.45)
) |>
  mutate(
    i = row_number(),
    cell_x0 = 72 + (i - 1) * 140,
    box_cx  = cell_x0 + 52, box_cy = 628,
    is_linear = name != "Translation"
  )

glyph_scale <- 42   # px per unit
to_canvas <- \(d) d |> mutate(px = box_cx + x * glyph_scale, py = box_cy - y * glyph_scale)

glyph_before <- blocks |> select(name, box_cx, box_cy) |>
  cross_join(square) |> to_canvas()

glyph_after <- blocks |>
  mutate(poly = map2(M, shift, \(M, s) {
    p <- t(M %*% t(as.matrix(square)))
    tibble(x = p[, 1] + s[1], y = p[, 2] + s[2])
  })) |>
  select(name, box_cx, box_cy, is_linear, poly) |>
  unnest(poly) |> to_canvas()

# the corner that started at (1, 1): shows where the square went
glyph_corner <- glyph_after |> group_by(name) |> slice(3) |> ungroup()

# ---- 3. The spiral network architecture ---------------------------
arch <- tribble(
  ~top,   ~bottom,
  "2",    "input\n(x, y)",
  "100",  "hidden\nlinear",
  "ReLU", "positive\npart (·)⁺",
  "2",    "embedding\n(to plot it)",
  "5",    "scores,\none per colour"
) |>
  mutate(
    i = row_number(),
    xmin = 842 + (i - 1) * 140, xmax = xmin + 104,
    ymin = 548, ymax = 616,
    fill = colorRampPalette(c("#1B4C46", accent))(n()),
    text_col = if_else(i == n(), bg, ink)
  )
arrows <- arch |> filter(i < n()) |> transmute(x = xmax + 8, xend = xmax + 28, y = 582)

# ---- 4. Free text blocks -----------------------------------------
sub_txt <- str_wrap(
  "A 1-megapixel photo is one point in a 3-million-dimensional space, and images we want to tell apart, like dogs and cats, sit in the same region. Linear and non-linear transformations move the points until the classes become linearly separable.",
  width = 50
)
spiral_txt <- str_wrap(
  "Five spiral arms, one colour each. The network stretches the space fabric until every colour sits in its own region, separable by a one-vs-all linear classifier.",
  width = 72
)

texts <- tribble(
  ~x,   ~y,  ~label,                                               ~size, ~family, ~face,   ~colour,  ~hjust, ~vjust, ~lh,
  72,   72,  "ALFREDO CANZIANI  ·  SPACE TRANSFORMATIONS",    14,    mono,    "plain", accent,   0,      1,      1,
  72,   104, "Classification\nis geometry:\nstretch the space.",  50,    sans,    "bold",  ink,      0,      1,      1.02,
  72,   290, sub_txt,                                              17,    sans,    "plain", ink_soft, 0,      1,      1.45,
  600,  72,  "THE SAME 1,000 POINTS  ·  FOUR TRANSFORMATIONS", 13,   mono,    "plain", ink_mute, 0,      1,      1,
  72,   500, "IN 2-D, A LINEAR MAP IS A MATRIX MULTIPLICATION",    13,    mono,    "plain", ink_mute, 0,      1,      1,
  72,   722, "Any matrix factorises by SVD:  W = U Σ Vᵀ  =  rotate/reflect · scale · rotate/reflect", 16, sans, "plain", ink_soft, 0, 1, 1,
  842,  500, "THE FIVE-COLOUR SPIRAL NETWORK",                     13,    mono,    "plain", ink_mute, 0,      1,      1,
  842,  700, spiral_txt,                                           16,    sans,    "plain", ink_soft, 0,      1,      1.45,
  72,   858, "Source: Alfredo Canziani — lecture notes “Transformations and motivation” & notebook 02-space_stretching (Atcold/pytorch-Deep-Learning)", 13, sans, "plain", "#6B7684", 0, 0.5, 1,
  1528, 858, "Created by @RProdigest using the tidyverse metapackage  ·  13.12.2026", 13, sans, "plain", "#8A95A3", 1, 0.5, 1
)

# ---- 5. Compose ----------------------------------------------------
p <- ggplot() +
  # dividers
  annotate("segment", x = 72, xend = 1528, y = 470, yend = 470, colour = rule, linewidth = 0.4) +
  annotate("segment", x = 800, xend = 800, y = 495, yend = 800, colour = rule, linewidth = 0.4) +

  # scatter panels
  geom_rect(data = panels, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
            fill = panel_bg, colour = rule, linewidth = 0.4) +
  geom_rect(data = tanh_box,
            aes(xmin = cxm - half, xmax = cxm + half, ymin = cym - half, ymax = cym + half),
            fill = NA, colour = ink_mute, linewidth = 0.3, linetype = "22") +
  geom_point(data = transformed, aes(cx, cy, colour = col), size = 0.8, alpha = 0.85, stroke = 0) +
  geom_text(data = panels, aes(xmin, ymin - 14, label = panel),
            family = mono, size = pt(13), colour = "#C6CED8", hjust = 0) +
  geom_text(data = panels, aes(xmin, ymax + 14, label = caption),
            family = sans, size = pt(14), colour = ink_soft, hjust = 0, vjust = 1, lineheight = 1.3) +

  # linear building blocks
  geom_polygon(data = glyph_before, aes(px, py, group = name),
               fill = NA, colour = "#3A4553", linewidth = 0.4, linetype = "22") +
  geom_polygon(data = glyph_after |> filter(is_linear), aes(px, py, group = name),
               fill = alpha(accent, 0.25), colour = accent, linewidth = 0.6) +
  geom_polygon(data = glyph_after |> filter(!is_linear), aes(px, py, group = name),
               fill = alpha(warn, 0.22), colour = warn, linewidth = 0.6) +
  geom_point(data = glyph_corner, aes(px, py), colour = ink, size = 1.6) +
  geom_point(data = blocks, aes(box_cx, box_cy), colour = ink_mute, size = 1.1) +   # origin
  geom_text(data = blocks, aes(cell_x0, 662, label = name),
            family = sans, fontface = "bold", size = pt(16), colour = ink, hjust = 0) +
  geom_text(data = blocks, aes(cell_x0, 684, label = rule, colour = if_else(is_linear, ink_mute, warn)),
            family = sans, size = pt(13), hjust = 0) +

  # architecture
  geom_rect(data = arch, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = fill)) +
  geom_text(data = arch, aes((xmin + xmax) / 2, (ymin + ymax) / 2, label = top, colour = text_col),
            family = sans, fontface = "bold", size = pt(24)) +
  geom_text(data = arch, aes(xmin, ymax + 14, label = bottom),
            family = sans, size = pt(13), colour = ink_mute, hjust = 0, vjust = 1, lineheight = 1.25) +
  geom_segment(data = arrows, aes(x = x, xend = xend, y = y, yend = y),
               colour = ink_mute, linewidth = 0.5,
               arrow = arrow(length = unit(5, "pt"), type = "closed")) +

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
plots_dir <- if (dir.exists("Plots")) "Plots" else if (dir.exists("../Plots")) "../Plots" else "."
out <- file.path(plots_dir, "space_stretching.png")
agg_png(out, width = W * 2, height = H * 2, res = 72 * 2, background = bg)
print(p)
invisible(dev.off())
message("Saved: ", normalizePath(out))
