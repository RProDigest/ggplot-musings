# Ants never quit: one trail, three obstacles, drawn entirely with the tidyverse
# Inspired by a poster shared online, creator unknown
# By @RProDigest
# install.packages(c("tidyverse", "ragg", "systemfonts"))
library(tidyverse)
set.seed(7)

# ---- Style -------------------------------------------------------------------
sky <- "#F5EDDF"; soil <- "#2A1F1A"; ink <- "#2A1F1A"; soft <- "#7C6A5C"
accent <- "#D8431A"; water <- "#4F95A3"; brick <- "#A9917A"; rock <- "#8A7768"
# Uses Inter (free, rsms.me/inter) when installed, otherwise Arial
font <- if ("Inter" %in% systemfonts::system_fonts()$family) "Inter" else "Arial"

# ---- The trail: canvas is 1000 x 1250 units, ground level at 430 --------------
g <- 430
trail <- bind_rows(
  tribble(~x, ~y,  -60, g,  118, g,  118, 612,  214, 612,  214, g,  400, g),
  tibble(x = seq(400, 590, 2), y = g - 16 + 4 * sin((x - 400) / 14)),  # swim
  tibble(x = c(592, 660), y = g),
  tibble(t = seq(0, 1, .01), x = 662 + 250 * t,                        # dig
         y = g - 150 * (1 - abs(2 * t - 1)^2.6)) |> select(x, y),
  tibble(x = 1080, y = g)
) |>
  distinct() |>
  mutate(d = cumsum(replace_na(sqrt((x - lag(x))^2 + (y - lag(y))^2), 0)))
at <- function(d) tibble(x = approx(trail$d, trail$x, d)$y,
                         y = approx(trail$d, trail$y, d)$y)

# ---- One ant, side view: facing right, feet on y = 0 --------------------------
oval <- function(part, cx, cy, a, b, tilt = 0) {
  t <- seq(0, 2 * pi, length.out = 40)
  tibble(part, x = cx + a * cos(t) * cos(tilt) - b * sin(t) * sin(tilt),
         y = cy + a * cos(t) * sin(tilt) + b * sin(t) * cos(tilt))
}
body <- bind_rows(
  oval("gaster", -14.5, 11, 9, 6, -.15), oval("waist", -4.2, 9.6, 2.2, 2.2),
  oval("thorax", 2.5, 11, 6, 3.5, .1),   oval("head", 13, 13, 5.2, 4.5, -.2))
limbs <- tribble(~part, ~x, ~y,
  "l1", 0, 10,  "l1", -6, 14,  "l1", -13, 0,    "l2", 2, 9,  "l2", 0, 13.5, "l2", -3, 0,
  "l3", 4, 9,   "l3", 8, 13,   "l3", 10, 0,     "l4", 1, 9,  "l4", -4, 9,   "l4", -8, 0,
  "l5", 3, 9,   "l5", 4, 7,    "l5", 4, 0,      "l6", 5, 9,  "l6", 11, 8,   "l6", 15, 0,
  "a1", 15, 16, "a1", 18, 23,  "a1", 25, 23,    "a2", 16, 15, "a2", 21, 20, "a2", 27, 18)

# ---- The colony: place and turn an ant at each distance along the trail -------
exit <- max(trail$d) - (1080 - 912)                 # where the tunnel surfaces
ants <- tibble(d = c(66, 130, 238, 297, 354, 412, 476, 532, 588, 704, 768, 862, 924,
                     986, 1084, exit - c(382, 320, 258, 196, 134, 72), exit + 42)) |>
  mutate(id = row_number(), at(d),
         back = at(d - 14), front = at(d + 14),
         angle = atan2(front$y - back$y, front$x - back$x),
         lead = d == max(d)) |>
  select(id, x0 = x, y0 = y, angle, lead)
place <- function(shape) crossing(ants, nest(shape, s = everything())) |>
  unnest(s) |>
  mutate(px = x0 + 1.12 * (x * cos(angle) - y * sin(angle)),
         py = y0 + 1.12 * (x * sin(angle) + y * cos(angle)),
         group = paste(id, part), col = if_else(lead, accent, "#17100C"))

# ---- Scenery ------------------------------------------------------------------
bricks <- expand_grid(row = 0:5, k = 0:2) |>
  mutate(off = if_else(row %% 2 == 0, 0, -24), x1 = pmax(120, 120 + 48 * k + off),
         x2 = pmin(212, 120 + 48 * (k + 1) + off), y1 = g + 30 * row, y2 = y1 + 30) |>
  filter(x2 > x1)
wall_x <- tibble(x = seq(400, 590, 2), y = g - 9 + 5 * sin((x - 400) / 14))
pool <- bind_rows(wall_x, tibble(t = seq(0, pi, .05), x = 495 + 95 * cos(t),
                                 y = g - 12 - 100 * sin(t)^.6) |> select(x, y))
basin <- tibble(x = c(400, 590, 590, 400), y = c(g + 1, g + 1, g - 14, g - 14))
boulder <- tibble(x = c(716, 712, 732, 764, 800, 838, 858, 856),
                  y = c(g - 4, 480, 536, 572, 580, 556, 496, g - 4))
facet <- tibble(x = c(732, 764, 800, 838, 806, 766), y = c(536, 572, 580, 556, 540, 528))
tunnel <- tibble(t = seq(-.03, 1.03, .01), x = 662 + 250 * t,
                 y = g - 150 * (1 - abs(2 * t - 1)^2.6)) |>
  mutate(dx = coalesce(lead(x), x) - coalesce(lag(x), x),
         dy = coalesce(lead(y), y) - coalesce(lag(y), y), n = sqrt(dx^2 + dy^2),
         x = x - 17 * dy / n, y = y + 17 * dx / n)
grit <- tibble(x = runif(420, 0, 1000), y = runif(420, 0, g - 14), s = runif(420, .2, 1.5)) |>
  filter(!(x < 480 & between(y, 120, 245)), !between(y, 30, 85))
labels <- tribble(~x, ~cause, ~effect,
                  165, "Block the path", "They climb.",
                  495, "Flood it",       "They swim.",
                  787, "Bury it",        "They dig.")

# ---- Draw ---------------------------------------------------------------------
lw  <- function(u) u / 100 * 96 / .pt                # canvas units to linewidth
txt <- function(x, y, s, px, col = ink, face = "bold", h = 0)
  annotate("text", x = x, y = y, label = s, size = px * .254, colour = col,
           family = font, fontface = face, hjust = h, vjust = 0)

p <- ggplot(mapping = aes(x, y)) +
  annotate("rect", xmin = 0, xmax = 1000, ymin = 0, ymax = g, fill = soil) +
  geom_point(data = grit, aes(size = s), colour = "#5A463A", alpha = .55) +
  scale_size_identity() +
  # Tunnel, pool, wall, boulder
  geom_path(data = tunnel, colour = sky, linewidth = lw(46), lineend = "butt", linejoin = "round") +
  geom_polygon(data = basin, fill = sky) +
  geom_polygon(data = pool, fill = "#3C7E8C") +
  geom_rect(data = bricks, aes(xmin = x1, xmax = x2, ymin = y1, ymax = y2),
            inherit.aes = FALSE, fill = brick, colour = sky, linewidth = lw(3)) +
  geom_polygon(data = boulder, fill = rock, colour = rock, linewidth = lw(10), linejoin = "round") +
  geom_polygon(data = facet, fill = "#A08D7D") +
  # Ants
  geom_path(data = place(limbs), aes(px, py, group = group, colour = col),
            linewidth = lw(1.9), lineend = "round", linejoin = "round") +
  geom_polygon(data = place(body), aes(px, py, group = group, fill = col)) +
  scale_colour_identity() + scale_fill_identity() +
  geom_polygon(data = pool, fill = water, alpha = .72) +   # water over the swimmers' legs
  # Words
  txt(56, 1040, "Ants", 158) +
  txt(56, 893, "never quit.", 158, accent) +
  txt(labels$x, 732, labels$cause, 30, soft, "plain", .5) +
  txt(labels$x, 682, labels$effect, 40, ink, "bold", .5) +
  txt(60, 194, "No complaints.", 44, "#C9B8A6", "plain") +
  txt(60, 138, "Just another way.", 44, sky) +
  txt(60, 48, "@RProDigest", 24, "#C9B8A6") +
  txt(940, 48, "Made with the tidyverse in R", 22, "#A39181", "plain", 1) +
  coord_cartesian(xlim = c(0, 1000), ylim = c(0, 1250), expand = FALSE) +
  theme_void() +
  theme(plot.background = element_rect(fill = sky, colour = NA))

# ---- Export: 4:5 portrait at 2160 x 2700 px -----------------------------------
# Saves into Plots/, whether run from this folder or from inside Code/
plots <- if (basename(getwd()) == "Code") file.path("..", "Plots") else "Plots"
dir.create(plots, showWarnings = FALSE)
ggsave(file.path(plots, "ants_never_quit.png"), p, width = 10, height = 12.5, dpi = 216,
       device = ragg::agg_png, bg = sky)
