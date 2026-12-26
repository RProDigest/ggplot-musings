# ------------------------------------------------------------------
# "In chess, the game ends when the king falls": a quote poster drawn
# entirely in ggplot2 and the tidyverse.
#
# The wooden board, the pieces, the crumpled note, its shadow and the
# lighting are all built from geoms: polygons, paths, segments, rasters
# of computed values and text. No image file is read at any point.
# Output: 5:6 PNG, 2000 x 2400 px.
# Run in R 4.1+ with
#   install.packages(c("tidyverse", "ragg", "systemfonts"))
# By @RProDigest
# 25th December 2026
# ------------------------------------------------------------------

library(tidyverse)

set.seed(2027)

# ---- Helpers -------------------------------------------------------

# Blend colour a into colour b by t (0 = a, 1 = b). t may be a vector.
mix <- function(a, b, t) {
  t <- pmin(pmax(t, 0), 1)
  ca <- grDevices::col2rgb(a) / 255
  cb <- grDevices::col2rgb(b) / 255
  grDevices::rgb(ca[1] + (cb[1] - ca[1]) * t,
                 ca[2] + (cb[2] - ca[2]) * t,
                 ca[3] + (cb[3] - ca[3]) * t)
}

smoothstep <- function(x) {
  x <- pmin(pmax(x, 0), 1)
  x * x * (3 - 2 * x)
}

# Smooth pseudo-random texture: sums of sine waves in random directions,
# with each octave twice the frequency and half the strength of the last.
wave_noise <- function(x, y, freq, octaves = 3, waves = 6, seed = 1) {
  set.seed(seed)
  out <- numeric(length(x))
  amp <- 1
  total <- 0
  for (o in seq_len(octaves)) {
    for (k in seq_len(waves)) {
      theta <- runif(1, 0, 2 * pi)
      phase <- runif(1, 0, 2 * pi)
      f <- freq * 2^(o - 1) * runif(1, 0.8, 1.25)
      out <- out + amp * sin(f * (cos(theta) * x + sin(theta) * y) + phase)
    }
    total <- total + amp * sqrt(waves / 2)
    amp <- amp / 2
  }
  out / total
}

# A regular grid of cell centres. Steps of 0.25 and 0.5 are exact in
# binary, which keeps geom_raster's grid free of rounding gaps.
grid_cells <- function(res, xlim = c(0, 100), ylim = c(0, 120)) {
  expand_grid(x = seq(xlim[1] + res / 2, xlim[2] - res / 2, by = res),
              y = seq(ylim[1] + res / 2, ylim[2] - res / 2, by = res))
}

# Positive shade lightens (white), negative shade darkens (black).
as_light <- function(df) {
  df |> mutate(fill = if_else(shade >= 0, "white", "black"),
               alpha = pmin(abs(shade), 1))
}

ellipse_angles <- function(n) seq(0, 2 * pi, length.out = n + 1)[-1]

# ---- Canvas and palette --------------------------------------------

# The canvas is 100 x 120 units: 1 unit = 20 px in the final PNG.
out_width_in <- 10
out_height_in <- 12
pt_per_unit <- 72 * out_width_in / 100

paper <- "#E3E0D9"
ink <- "#141312"
black_tones <- c("#0A0807", "#2A2421", "#8A7E75")  # shadow, body, highlight
cream_tones <- c("#8D7354", "#D6C29F", "#F7EEDC")

# ---- 1. The board, seen in perspective -----------------------------

# Board squares live on a flat plane (u across, v away from the viewer)
# and are projected onto the canvas. Squares shrink and the files
# converge as they recede, as they do through a camera lens.
board <- list(cx = 51.5, uc = 2, S = 48.7, A = 54.5, b = 0.09, y0 = -56.8)
proj_x <- function(u, v) board$cx + (u - board$uc) * board$S / (1 + board$b * v)
proj_y <- function(v) board$y0 + board$A * v / (1 + board$b * v)

squares <- expand_grid(i = -1:4, j = 1:5) |>
  mutate(id = row_number(),
         dark = (i + j) %% 2 == 0,
         grain = if_else(runif(n()) < 0.5, "along", "across"),
         fill = if_else(dark,
                        mix("#2E1C13", "#4A2F20", runif(n())),
                        mix("#B98D5D", "#CFA676", runif(n()))))

square_polys <- squares |>
  mutate(corners = map2(i, j, \(i, j) tibble(u = c(i, i + 1, i + 1, i),
                                             v = c(j, j, j + 1, j + 1)))) |>
  unnest(corners) |>
  mutate(x = proj_x(u, v), y = proj_y(v))

# Wood grain: gently wavy lines across each square. Grain direction is
# chosen per square, as on an inlaid board.
grain_lines <- function(i, j, dark, grain, id, ...) {
  n <- if (dark) 26 else 18
  m <- 30
  base <- runif(n, 0.02, 0.98)
  amp <- runif(n, 0.004, 0.018)
  freq <- runif(n, 4, 14)
  phase <- runif(n, 0, 2 * pi)
  cols <- if (dark) {
    mix("#5C3B27", "#7A5136", runif(n))
  } else {
    if_else(runif(n) < 0.3,
            mix("#D8B384", "#E6C999", runif(n)),
            mix("#8C6238", "#A3784A", runif(n)))
  }
  alphas <- if (dark) runif(n, 0.18, 0.40) else runif(n, 0.12, 0.30)
  widths <- runif(n, 0.15, 0.55)
  along <- grain == "along"
  tibble(line = rep(seq_len(n), each = m),
         a = rep(seq(0, 1, length.out = m), times = n)) |>
    mutate(b = base[line] + amp[line] * sin(freq[line] * a + phase[line]) +
             0.006 * sin(3 * freq[line] * a),
           b = pmin(pmax(b, 0.004), 0.996),
           u = i + if (along) a else b,
           v = j + if (along) b else a,
           x = proj_x(u, v),
           y = proj_y(v),
           group = paste(id, line),
           colour = cols[line],
           alpha = alphas[line],
           lw = widths[line])
}
grain <- pmap(squares, grain_lines) |> list_rbind()

# Speckle: short fibres that give the light squares their mottled look.
speckle <- function(i, j, dark, grain, ...) {
  n <- if (dark) 260 else 700
  along <- grain == "along"
  a <- runif(n, 0.01, 0.95)
  b <- runif(n, 0.01, 0.99)
  len <- runif(n, 0.008, 0.035)
  pal <- if (dark) c("#1D120C", "#6E4A33") else c("#7D5530", "#E3C69B", "#9A6D40")
  tibble(u = i + if (along) a else b,
         v = j + if (along) b else a,
         u2 = u + if (along) len else 0,
         v2 = v + if (along) 0 else len,
         colour = sample(pal, n, replace = TRUE),
         alpha = runif(n, 0.15, 0.45))
}
speckles <- pmap(squares, speckle) |>
  list_rbind() |>
  mutate(x = proj_x(u, v), y = proj_y(v),
         xend = proj_x(u2, v2), yend = proj_y(v2))

# Thin dark joints between squares. The projection keeps straight
# lines straight, so each joint is a single segment.
seams <- bind_rows(
  tibble(u = -1:5) |>
    mutate(x = proj_x(u, 1), y = proj_y(1), xend = proj_x(u, 6), yend = proj_y(6)),
  tibble(v = 1:6) |>
    mutate(x = proj_x(-1, v), y = proj_y(v), xend = proj_x(5, v), yend = proj_y(v))
)

# Warm pool of light on the upper board, falling away to the corners.
board_light <- grid_cells(0.5) |>
  mutate(d = sqrt(((x - 62) / 38)^2 + ((y - 92) / 30)^2),
         shade = 0.10 * exp(-d^2) -
           0.16 * smoothstep((d - 0.9) / 1.4) +
           0.03 * wave_noise(x, y, 0.08, 3, 6, seed = 11)) |>
  as_light()

# ---- 2. The pieces -------------------------------------------------

# A turned piece is a stack of ellipses (its horizontal slices), drawn
# from the base upwards. Each slice is shaded by the slope of the
# profile: faces that turn up catch the light, overhangs fall into
# shade. Two inner ellipses, shifted left, add the rounded highlight.
lathe <- function(profile, x0, y0, R, H, tones, tilt = 0.34, n = 180) {
  p <- approx(profile$h, profile$r, n = n)
  slope <- c(diff(p$y) / diff(p$x), 0) * R / H
  steps <- tibble(k = seq_len(n), h = p$x, r = p$y,
                  lit = smoothstep(0.45 - 0.45 * slope))
  layers <- tibble(layer = 1:3,
                   sx = c(1, 0.78, 0.32),
                   dx = c(0, -0.12, -0.42),
                   sy = c(1, 0.80, 0.55))
  expand_grid(steps, layers) |>
    mutate(colour = case_when(
             layer == 1 ~ mix(tones[1], tones[2], 0.15 + 0.35 * lit),
             layer == 2 ~ mix(tones[1], tones[2], 0.45 + 0.55 * lit),
             TRUE ~ mix(tones[2], tones[3], lit)),
           order = (k - 1) * 3 + layer) |>
    expand_grid(th = ellipse_angles(48)) |>
    mutate(rx = r * R * sx,
           x = x0 + dx * r * R + rx * cos(th),
           y = y0 + h * H + rx * tilt * sy * sin(th)) |>
    select(order, x, y, colour)
}

# A sphere (the pawn's head): concentric discs drifting towards the
# light source, upper left.
sphere <- function(cx, cy, rad, tones, n = 26) {
  tibble(k = seq_len(n), tt = (k - 1) / (n - 1)) |>
    mutate(colour = if_else(tt < 0.7,
                            mix(tones[1], tones[2], tt / 0.7),
                            mix(tones[2], tones[3], (tt - 0.7) / 0.3)),
           rr = rad * (1 - 0.88 * tt),
           ccx = cx - 0.38 * rad * tt,
           ccy = cy + 0.30 * rad * tt,
           order = k) |>
    expand_grid(th = ellipse_angles(72)) |>
    mutate(x = ccx + rr * cos(th), y = ccy + rr * sin(th)) |>
    select(order, x, y, colour)
}

# Profiles: height h (0 = base) against radius r (1 = base radius).
pawn_profile <- tribble(
  ~h,    ~r,
  0.000, 0.96,  0.015, 1.00,  0.070, 1.00,  0.090, 0.93,
  0.115, 0.96,  0.140, 0.91,  0.170, 0.80,  0.210, 0.70,
  0.270, 0.60,  0.350, 0.50,  0.450, 0.42,  0.530, 0.39,
  0.555, 0.46,  0.575, 0.70,  0.605, 0.70,  0.625, 0.55,
  0.645, 0.44,  0.670, 0.40
)
base_profile <- tribble(
  ~h,    ~r,
  0.00, 0.95,  0.02, 1.00,  0.10, 1.00,  0.13, 0.92,
  0.17, 0.95,  0.21, 0.86,  0.27, 0.72,  0.35, 0.62,
  0.60, 0.55,  1.00, 0.52
)

pawn <- list(x = 28, y = 88.5, R = 10, H = 34, head = 6.8)

pieces <- bind_rows(
  # Two cream pieces at the far edge, cut off by the frame
  lathe(base_profile, 39.5, 108.5, 5.2, 40, cream_tones, tilt = 0.26) |>
    mutate(group = order),
  lathe(base_profile, 95.5, 107.5, 6.5, 40, cream_tones, tilt = 0.26) |>
    mutate(group = 1e4 + order),
  # The black pawn: body, then head
  lathe(pawn_profile, pawn$x, pawn$y, pawn$R, pawn$H, black_tones) |>
    mutate(group = 2e4 + order),
  sphere(pawn$x, pawn$y + 0.67 * pawn$H + 0.75 * pawn$head, pawn$head,
         black_tones) |>
    mutate(group = 3e4 + order)
)

# Soft shadows: stacks of faint ellipses that darken towards the middle.
soft_ellipse <- function(name, cx, cy, rx, ry, strength, layers = 12, shrink = 0.45) {
  tibble(k = seq_len(layers),
         s = 1 - (1 - shrink) * (k - 1) / (layers - 1)) |>
    expand_grid(th = ellipse_angles(60)) |>
    mutate(x = cx + rx * s * cos(th),
           y = cy + ry * s * sin(th),
           alpha = strength / layers,
           group = paste(name, k))
}

piece_shadows <- bind_rows(
  soft_ellipse("pawn cast", 41, 92, 12, 6.5, 0.55, 14, 0.30),
  soft_ellipse("pawn contact", 28.6, 88.0, 11.2, 4.2, 0.60, 8, 0.75),
  soft_ellipse("cream a cast", 45, 110, 6, 3, 0.35, 10, 0.35),
  soft_ellipse("cream a contact", 39.8, 108.2, 6, 1.8, 0.45, 6, 0.75),
  soft_ellipse("cream b contact", 95.8, 107.2, 7.5, 2.2, 0.45, 6, 0.75)
)

# ---- 3. The crumpled note ------------------------------------------

# The note is a four-cornered sheet, slightly turned and wider at the
# near edge. note_x() and note_y() map sheet coordinates (s across,
# t down, both 0 to 1) onto the canvas.
note_tl <- c(8, 85)
note_tr <- c(91.5, 81.3)
note_br <- c(98.8, 16.2)
note_bl <- c(1.5, 19.6)
corner <- function(k, s, t) {
  (1 - s) * (1 - t) * note_tl[k] + s * (1 - t) * note_tr[k] +
    s * t * note_br[k] + (1 - s) * t * note_bl[k]
}
note_x <- function(s, t) corner(1, s, t)
note_y <- function(s, t) corner(2, s, t)

# Ragged edges: each side wanders a little.
edge <- seq(0, 1, length.out = 90)
jitter_edge <- function(seed) 0.0028 * wave_noise(edge * 40, 0, 1, 3, 4, seed)
outline <- bind_rows(
  tibble(s = edge, t = jitter_edge(21)),
  tibble(s = 1 + jitter_edge(22), t = edge),
  tibble(s = rev(edge), t = 1 + jitter_edge(23)),
  tibble(s = jitter_edge(24), t = rev(edge))
) |>
  mutate(x = note_x(s, t), y = note_y(s, t))
outline_closed <- bind_rows(outline, slice(outline, 1))

# Drop shadow: the outline, enlarged and pushed down-right, ten times.
centre <- c(mean(outline$x), mean(outline$y))
note_shadow <- map(1:10, \(k) outline |>
                     mutate(x = centre[1] + (x - centre[1]) * (1 + 0.0025 * k) + 0.22 * k,
                            y = centre[2] + (y - centre[2]) * (1 + 0.0025 * k) - 0.28 * k,
                            k = k)) |>
  list_rbind()
note_contact <- outline |> mutate(x = x + 0.3, y = y - 0.35)

# Paper shading: broad unevenness, a crinkled middle band and fine
# tooth, darker towards the left. It fades out before the edge so the
# outline stays clean.
quad <- tibble(px = c(note_tl[1], note_tr[1], note_br[1], note_bl[1]),
               py = c(note_tl[2], note_tr[2], note_br[2], note_bl[2]))
inside_dist <- function(x, y) {
  map(1:4, \(e) {
    q <- e %% 4 + 1
    ex <- quad$px[q] - quad$px[e]
    ey <- quad$py[q] - quad$py[e]
    -(ex * (y - quad$py[e]) - ey * (x - quad$px[e])) / sqrt(ex^2 + ey^2)
  }) |>
    reduce(pmin)
}
paper_shade <- grid_cells(0.25, c(1, 99.5), c(15.5, 85.5)) |>
  mutate(d = inside_dist(x, y)) |>
  filter(d > 0.35) |>
  mutate(s = (x - 1.5) / 97.3,
         shade = 0.050 * wave_noise(x, y, 0.09, 3, 6, seed = 31) +
           0.035 * wave_noise(x, y, 0.45, 3, 7, seed = 32) +
           0.020 * wave_noise(x, y, 1.60, 2, 7, seed = 33) -
           0.055 * (1 - s) +
           0.030 * smoothstep((x - 55) / 40),
         shade = 1.6 * shade * smoothstep((d - 0.35) / 1.8)) |>
  as_light()

# Long, soft folds across the sheet.
folds <- tribble(
  ~fold, ~s,   ~t,
  1,     0.00, 0.36,  1, 0.30, 0.33,  1, 0.62, 0.37,  1, 1.00, 0.43,
  2,     0.58, 0.00,  2, 0.63, 0.45,  2, 0.69, 1.00,
  3,     0.00, 0.78,  3, 0.40, 0.74,  3, 1.00, 0.70
) |>
  group_by(fold) |>
  reframe(s = approx(seq_along(s), s, n = 60)$y,
          t = approx(seq_along(t), t, n = 60)$y) |>
  mutate(t = t + 0.004 * wave_noise(s * 30, t * 30, 1, 2, 4, seed = 41),
         x = note_x(s, t), y = note_y(s, t))

# Crinkles: hundreds of tiny wandering creases, each a light ridge with
# a darker twin just below it.
n_crinkles <- 1600
crinkles <- tibble(id = seq_len(n_crinkles),
                   s0 = runif(n_crinkles, 0.015, 0.985),
                   t0 = runif(n_crinkles, 0.020, 0.980),
                   ang = runif(n_crinkles, 0, 2 * pi),
                   len = rexp(n_crinkles, 1 / 0.006) + 0.002) |>
  expand_grid(step = 0:4) |>
  group_by(id) |>
  mutate(turn = cumsum(runif(n(), -0.9, 0.9)),
         ds = len * cos(ang + turn),
         dt = len * 1.3 * sin(ang + turn),
         s = pmin(pmax(s0 + cumsum(ds) - ds[1], 0.01), 0.99),
         t = pmin(pmax(t0 + cumsum(dt) - dt[1], 0.01), 0.99)) |>
  ungroup() |>
  mutate(x = note_x(s, t), y = note_y(s, t))

# ---- 4. The quote --------------------------------------------------

# A heavy condensed sans, as on the original. The first font found is
# used; install Roboto Condensed for the closest match.
font_candidates <- c("Roboto Condensed", "Archivo Narrow", "Arial Narrow",
                     "Liberation Sans Narrow", "Helvetica Neue", "Arial",
                     "Inter", "Liberation Sans")
installed <- if (requireNamespace("systemfonts", quietly = TRUE)) {
  unique(systemfonts::system_fonts()$family)
} else {
  character()
}
font <- c(intersect(font_candidates, installed), "sans")[1]
message("Font used: ", font)

# Width of a label in points at a font size of 1 pt. systemfonts 1.2.4
# replaced string_width()'s `bold` argument with `weight`, so the call
# uses whichever one the installed version takes.
measure <- function(label) {
  w <- tryCatch({
    if (utils::packageVersion("systemfonts") >= "1.2.4") {
      systemfonts::string_width(label, family = font, weight = "bold",
                                size = 100, res = 72)
    } else {
      systemfonts::string_width(label, family = font, bold = TRUE,
                                size = 100, res = 72)
    }
  }, error = function(e) NA_real_)
  if (length(w) == 0 || is.na(w[1])) w <- nchar(label) * 100 * 0.56
  w[1] / 100
}

# Each line sits on the sheet, so it takes the sheet's tilt and grows
# slightly towards the near (lower) edge.
note_width <- function(t) sqrt((note_x(1, t) - note_x(0, t))^2 +
                                 (note_y(1, t) - note_y(0, t))^2)
note_angle <- function(t) atan2(note_y(1, t) - note_y(0, t),
                                note_x(1, t) - note_x(0, t)) * 180 / pi
s_left <- 0.058

quote <- tibble(
  label = c("IN CHESS", "THE GAME ENDS WHEN", "THE KING FALLS",
            "NOT WHEN", "A PAWN TAKES", "YOUR QUEEN"),
  t = c(0.165, 0.310, 0.455, 0.600, 0.755, 0.905)
)
# The longest line fills 83.5% of the sheet's width; the rest follow.
ref_pt <- 0.835 * note_width(quote$t[2]) * pt_per_unit / measure(quote$label[2])
quote <- quote |>
  mutate(size = ref_pt * note_width(t) / note_width(t[2]) / .pt,
         x = note_x(s_left, t),
         y = note_y(s_left, t),
         angle = note_angle(t))

# Ink bleed: faint copies a hair's width off in four directions.
bleed <- expand_grid(quote, tibble(dx = c(0.07, -0.07, 0, 0),
                                   dy = c(0, 0, 0.07, -0.07))) |>
  mutate(x = x + dx, y = y + dy)

# Worn print: flecks of paper over the ink, plus a little dust.
flecks <- bind_rows(
  tibble(s = runif(3000, 0.03, 0.92), t = runif(3000, 0.08, 0.94),
         colour = paper, alpha = runif(3000, 0.35, 0.80),
         size = runif(3000, 0.15, 0.50)),
  tibble(s = runif(250, 0.02, 0.98), t = runif(250, 0.02, 0.98),
         colour = "#6D6A64", alpha = 0.25, size = runif(250, 0.10, 0.30))
) |>
  mutate(x = note_x(s, t), y = note_y(s, t))

# ---- 5. Final light ------------------------------------------------

vignette <- grid_cells(0.5) |>
  mutate(d = sqrt(((x - 55) / 62)^2 + ((y - 66) / 74)^2),
         shade = -0.60 * smoothstep((d - 0.5) / 0.8)) |>
  as_light()

# ---- 6. Assemble ---------------------------------------------------

p <- ggplot() +
  # Board
  geom_polygon(data = square_polys, aes(x, y, group = id, fill = fill),
               colour = NA) +
  geom_path(data = grain, aes(x, y, group = group, colour = colour,
                              alpha = alpha, linewidth = lw),
            lineend = "round") +
  geom_segment(data = speckles, aes(x, y, xend = xend, yend = yend,
                                    colour = colour, alpha = alpha),
               linewidth = 0.3, lineend = "round") +
  geom_segment(data = seams, aes(x, y, xend = xend, yend = yend),
               colour = "#1A0F09", alpha = 0.55, linewidth = 0.35) +
  annotate("rect", xmin = 0, xmax = 100, ymin = 0, ymax = 120,
           fill = "#8A4B12", alpha = 0.07) +
  geom_raster(data = board_light, aes(x, y, fill = fill, alpha = alpha),
              interpolate = TRUE) +
  # Pieces
  geom_polygon(data = piece_shadows, aes(x, y, group = group, alpha = alpha),
               fill = "black", colour = NA) +
  geom_polygon(data = pieces, aes(x, y, group = group, fill = colour),
               colour = NA) +
  # Note: shadow, sheet, shading, folds, crinkles, edge
  geom_polygon(data = note_shadow, aes(x, y, group = k),
               fill = "black", alpha = 0.04, colour = NA) +
  geom_polygon(data = note_contact, aes(x, y), fill = "black", alpha = 0.30,
               colour = NA) +
  geom_polygon(data = outline, aes(x, y), fill = paper, colour = NA) +
  geom_raster(data = paper_shade, aes(x, y, fill = fill, alpha = alpha),
              interpolate = TRUE) +
  geom_path(data = folds, aes(x, y, group = fold),
            colour = "#8A867E", alpha = 0.10, linewidth = 0.9) +
  geom_path(data = folds, aes(x - 0.12, y + 0.10, group = fold),
            colour = "white", alpha = 0.28, linewidth = 0.5) +
  geom_path(data = crinkles, aes(x + 0.07, y - 0.07, group = id),
            colour = "#7F7B73", alpha = 0.16, linewidth = 0.22) +
  geom_path(data = crinkles, aes(x, y, group = id),
            colour = "white", alpha = 0.32, linewidth = 0.22) +
  geom_path(data = outline_closed, aes(x, y), colour = "#8E8A82",
            alpha = 0.04, linewidth = 2.4) +
  geom_path(data = outline_closed, aes(x, y), colour = "#8E8A82",
            alpha = 0.06, linewidth = 1.4) +
  geom_path(data = outline_closed, aes(x, y), colour = "#8E8A82",
            alpha = 0.10, linewidth = 0.7) +
  geom_path(data = outline_closed, aes(x, y), colour = "#8E8A82",
            alpha = 0.35, linewidth = 0.3) +
  # Quote
  geom_text(data = bleed, aes(x, y, label = label, size = size, angle = angle),
            family = font, fontface = "bold", hjust = 0, vjust = 0,
            colour = ink, alpha = 0.07) +
  geom_text(data = quote, aes(x, y, label = label, size = size, angle = angle),
            family = font, fontface = "bold", hjust = 0, vjust = 0,
            colour = ink, alpha = 0.94) +
  geom_point(data = flecks, aes(x, y, colour = colour, alpha = alpha,
                                size = size),
             stroke = 0) +
  # Credit, on the near light square
  annotate("text", x = 93.5, y = 2.6, label = "@RProDigest  |  drawn entirely in ggplot2",
           hjust = 1, vjust = 0, family = font, size = 2.9,
           colour = "#3B2418", alpha = 0.75) +
  # Light falloff and a warm grade over everything
  geom_raster(data = vignette, aes(x, y, fill = fill, alpha = alpha),
              interpolate = TRUE) +
  annotate("rect", xmin = 0, xmax = 100, ymin = 0, ymax = 120,
           fill = "#FFB066", alpha = 0.035) +
  scale_fill_identity() +
  scale_colour_identity() +
  scale_alpha_identity() +
  scale_linewidth_identity() +
  scale_size_identity() +
  coord_fixed(xlim = c(0, 100), ylim = c(0, 120), expand = FALSE) +
  theme_void() +
  theme(plot.margin = margin(0, 0, 0, 0),
        plot.background = element_rect(fill = "#1B120C", colour = NA))

# Saves into Plots/ whether you run it from the project folder or from
# Code/, and creates Plots/ on the first run
plots_dir <- if (basename(getwd()) == "Code") "../Plots" else "Plots"
dir.create(plots_dir, showWarnings = FALSE)
out <- file.path(plots_dir, "chess_quote.png")
# 10 x 12 in at 200 dpi = 2000 x 2400 px (5:6)
ggsave(out, p, width = out_width_in, height = out_height_in, units = "in",
       dpi = 200, device = ragg::agg_png, bg = "#1B120C")
