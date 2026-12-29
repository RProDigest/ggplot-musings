# Ants never quit: one trail, three obstacles, drawn entirely with the tidyverse
# Inspired by a poster shared online, creator unknown
# By @RProDigest
# install.packages(c("tidyverse", "ragg", "systemfonts"))
library(tidyverse)
set.seed(7)

# ---- Style -------------------------------------------------------------------
sky <- "#F6EEE0"; ink <- "#241813"; ant <- "#1B110D"; soft <- "#7C6A5C"
soils <- c("#3A2A22", "#302219", "#261A14"); accent <- "#DB4118"
# Uses Inter (free, rsms.me/inter) when installed, otherwise Arial
font <- if ("Inter" %in% systemfonts::system_fonts()$family) "Inter" else "Arial"

# ---- The trail: canvas is 1000 x 1250 units, ground level at 500 --------------
g <- 500; wall <- c(130, 230); pool <- c(400, 600); dig <- c(694, 906)
wave <- function(x) g - 17 + 4 * sin((x - pool[1]) / 15)
burrow <- function(t) g - 166 * (1 - abs(2 * t - 1)^3.2)
trail <- bind_rows(
  tribble(~part, ~x, ~y, "start", -80, g, "start", wall[1], g,
          "wall", wall[1], g + 198, "wall", wall[2], g + 198, "wall", wall[2], g,
          "path", pool[1], g),
  tibble(part = "pool", x = seq(pool[1], pool[2], 2), y = wave(x)),
  tibble(part = "path", x = c(pool[2], dig[1]), y = g),
  tibble(part = "dig", t = seq(0, 1, .01), x = dig[1] + diff(dig) * t, y = burrow(t)),
  tibble(part = "end", x = c(dig[2] + 1, 1080), y = g)) |>
  select(-t) |>
  mutate(d = cumsum(sqrt((x - lag(x, default = -80))^2 + (y - lag(y, default = g))^2))) |>
  distinct(d, .keep_all = TRUE)
at   <- function(d) tibble(x = approx(trail$d, trail$x, d)$y,
                           y = approx(trail$d, trail$y, d)$y)
past <- slice(trail, 5:n())                          # after the wall, x only increases
d_at <- function(x) approx(past$x, past$d, x, ties = "ordered")$y
w0   <- wall[1] + 80                                  # distance at the foot of the wall

# ---- One ant, side view: facing right, feet on y = 0 --------------------------
oval <- function(part, cx, cy, a, b, tilt = 0, taper = 0) {
  t <- seq(0, 2 * pi, length.out = 60); r <- b * (1 + taper * cos(t))
  tibble(part, x = cx + a * cos(t) * cos(tilt) - r * sin(t) * sin(tilt),
         y = cy + a * cos(t) * sin(tilt) + r * sin(t) * cos(tilt))
}
body <- bind_rows(
  oval("1 gaster", -15.5, 12, 10, 6.6, -.12, -.12), oval("2 waist", -4.6, 10.4, 1.9, 2.5),
  oval("3 thorax", 2.4, 12, 6.3, 3.3, .12, .2), oval("4 neck", 9, 13, 2, 1.7),
  oval("5 head", 14.2, 13.8, 5.4, 4.6, -.25, -.1), oval("6 jaw", 19.2, 11.2, 2.4, 1.1, -.7))
shine <- oval("7 shine", -16.5, 14.8, 5.6, 1.5, -.1)
eye   <- oval("8 eye", 15.4, 15, 1.15, 1.25)
leg <- function(part, hip, knee, foot) {                 # a bent leg, smoothed
  t <- seq(0, 1, .1)
  tibble(part, x = (1 - t)^2 * hip[1] + 2 * t * (1 - t) * knee[1] + t^2 * foot[1],
         y = (1 - t)^2 * hip[2] + 2 * t * (1 - t) * knee[2] + t^2 * foot[2])
}
limbs <- function(step) bind_rows(
  leg("a", c(0, 11),  c(-10, 24), c(-15 + step, 0)), leg("b", c(2.5, 10.5), c(0, 22), c(-4 - step, 0)),
  leg("c", c(5, 11),  c(12, 24),  c(13 + step, 0)),  leg("d", c(0, 10),  c(-7, 16), c(-10 - step, 0)),
  leg("e", c(2.5, 10), c(4, 16),  c(3 + step, 0)),   leg("f", c(5, 10.5), c(13, 18), c(18 - step, 0)),
  leg("g", c(16, 17), c(17, 28),  c(26, 25)),        leg("h", c(17, 16), c(21, 25), c(29, 19)))

# ---- The colony: place and turn an ant at each distance along the trail -------
start <- d_at(dig[1])
ants <- tibble(d = c(58, 142, w0 + c(66, 150, 249, 352, 436), d_at(c(322, 452, 546, 648)),
                     start + c(58, 152, 246, 340), d_at(954))) |>
  mutate(id = row_number(), at(d), back = at(d - 16), front = at(d + 16),
         angle = atan2(front$y - back$y, front$x - back$x),
         step = rep_len(c(0, 2.6, -2.2), n()), lead = d == max(d)) |>
  mutate(y = if_else(between(x, pool[1], pool[2]), y - 9, y)) |>   # swimmers sit low
  select(id, x0 = x, y0 = y, angle, step, lead)
place <- function(data) data |>
  mutate(px = x0 + 1.42 * (x * cos(angle) - y * sin(angle)),
         py = y0 + 1.42 * (x * sin(angle) + y * cos(angle)),
         group = paste(id, part), col = if_else(lead, accent, ant))
copies <- function(shape) crossing(ants, nest(shape, s = everything())) |> unnest(s) |> place()
legs   <- ants |> mutate(s = map(step, limbs)) |> unnest(s) |> place()

# ---- Scenery ------------------------------------------------------------------
bricks <- expand_grid(row = 0:5, k = 0:2) |>
  mutate(x1 = pmax(wall[1] + 2, wall[1] + 2 + 48 * k - if_else(row %% 2 == 0, 0, 24)),
         x2 = pmin(wall[2] - 2, wall[1] + 2 + 48 * (k + 1) - if_else(row %% 2 == 0, 0, 24)),
         y1 = g + 33 * row, fill = sample(c("#B4957A", "#AB8B70", "#BD9F85"), n(), TRUE)) |>
  filter(x2 > x1)
strata <- expand_grid(layer = 1:2, x = seq(0, 1000, 5)) |>
  mutate(top = c(345, 262)[layer] + 9 * sin(x / c(120, 165)[layer] + layer) + 4 * sin(x / 41),
         fill = soils[layer + 1])
bowl <- function(drop = 0) bind_rows(                 # the pool, filled up to a level
  tibble(x = seq(pool[1], pool[2], 2), y = wave(x)),
  tibble(t = seq(0, pi, .02), x = mean(pool) + 100 * cos(t),
         y = g - 17 - 112 * sin(t)^.6) |> select(x, y)) |>
  mutate(y = pmin(y, wave(x + drop) - drop))
gap  <- tibble(x = pool[c(1, 2, 2, 1)], y = g + c(1, 1, -24, -24))
rim  <- tribble(~x, ~y, -72, -5, -80, 48, -64, 108, -32, 146, 12, 156, 50, 130, 74, 76, 70, -5)
core <- tribble(~x, ~y, -28, 84, 18, 96, 6, 34)
rock <- tribble(~a, ~b, ~c, ~fill,                      # corners: 1-8 rim, 9-11 core
  1, 2, 11, "#8E7A6A",  2, 9, 11, "#9C8877",  2, 3, 9, "#A99684",  3, 4, 9, "#B9A694",
  4, 5, 10, "#BFAD9B",  4, 9, 10, "#AE9B89",  5, 6, 10, "#9F8C7B", 6, 7, 10, "#86725F",
  7, 10, 11, "#7B6858", 9, 10, 11, "#9A8776", 7, 8, 11, "#75634F", 1, 8, 11, "#7B6857") |>
  mutate(id = row_number()) |>
  pivot_longer(a:c, values_to = "k") |>
  mutate(slice(bind_rows(rim, core), k), x = .9 * x + mean(dig), y = .98 * y + g)
tunnel <- tibble(t = seq(-.03, 1.03, .01), x = dig[1] + diff(dig) * t, y = burrow(t)) |>
  mutate(dx = coalesce(lead(x), x) - coalesce(lag(x), x),
         dy = coalesce(lead(y), y) - coalesce(lag(y), y), n = sqrt(dx^2 + dy^2),
         x = x - 20 * dy / n, y = y + 20 * dx / n)
grit <- tibble(x = runif(380, 0, 1000), y = runif(380, 0, g - 16), s = runif(380, .2, 1.7)) |>
  filter(!(x < 500 & between(y, 128, 262)), !between(y, 34, 92))
labels <- tribble(~x, ~cause, ~effect,
                  mean(wall), "Block the path", "They climb.",
                  mean(pool), "Flood it",       "They swim.",
                  mean(dig),  "Bury it",        "They dig.")

# ---- Draw ---------------------------------------------------------------------
lw  <- function(u) u / 100 * 96 / .pt                # canvas units to linewidth
txt <- function(x, y, s, px, col = ink, face = "bold", h = 0)
  annotate("text", x = x, y = y, label = s, size = px * .254, colour = col,
           family = font, fontface = face, hjust = h, vjust = 0)
walked <- filter(trail, d <= d_at(dig[2] + 1)) |> add_row(x = 975, y = g)

p <- ggplot(mapping = aes(x, y)) +
  # Ground, tunnel, pool
  annotate("rect", xmin = 0, xmax = 1000, ymin = 0, ymax = g, fill = soils[1]) +
  geom_area(data = strata, aes(y = top, group = layer, fill = fill), position = "identity") +
  geom_point(data = grit, aes(size = s), colour = "#6B5446", alpha = .5) +
  geom_path(data = tunnel, colour = sky, linewidth = lw(46), linejoin = "round") +
  geom_polygon(data = gap, fill = sky) +
  geom_polygon(data = bowl(), fill = "#3F8796") +
  geom_polygon(data = bowl(32), fill = "#347684") +
  geom_polygon(data = bowl(66), fill = "#2A6572") +
  # Wall and boulder
  geom_rect(data = bricks, aes(xmin = x1, xmax = x2, ymin = y1, ymax = y1 + 33, fill = fill),
            inherit.aes = FALSE, colour = sky, linewidth = lw(3)) +
  geom_polygon(data = rock, aes(group = id, fill = fill, colour = fill), linewidth = lw(.8)) +
  # The route, then the ants
  geom_path(data = walked, colour = accent, linewidth = lw(3.6), linejoin = "round") +
  geom_path(data = legs, aes(px, py, group = group, colour = col), linewidth = lw(2.3),
            lineend = "round", linejoin = "round") +
  geom_polygon(data = copies(body), aes(px, py, group = group, fill = col)) +
  geom_polygon(data = copies(shine), aes(px, py, group = group), fill = "white", alpha = .2) +
  geom_polygon(data = copies(eye), aes(px, py, group = group), fill = sky) +
  geom_polygon(data = bowl(), fill = "#3F8796", alpha = .5) +   # water over the legs
  scale_colour_identity() + scale_fill_identity() + scale_size_identity() +
  # Words
  txt(54, 1070, "Ants", 160) +
  txt(54, 925, "never quit.", 160, accent) +
  txt(labels$x, 818, labels$cause, 30, soft, "plain", .5) +
  txt(labels$x, 770, labels$effect, 40, ink, "bold", .5) +
  txt(60, 208, "No complaints.", 46, "#CDBCA9", "plain") +
  txt(60, 150, "Just another way.", 46, sky) +
  txt(60, 54, "@RProDigest", 24, "#CDBCA9") +
  txt(940, 54, "Made with the tidyverse in R", 22, "#A89686", "plain", 1) +
  coord_cartesian(xlim = c(0, 1000), ylim = c(0, 1250), expand = FALSE) +
  theme_void() +
  theme(plot.background = element_rect(fill = sky, colour = NA))

# ---- Export: 4:5 portrait at 2160 x 2700 px -----------------------------------
# Saves into Plots/, whether run from this folder or from inside Code/
plots <- if (basename(getwd()) == "Code") file.path("..", "Plots") else "Plots"
dir.create(plots, showWarnings = FALSE)
ggsave(file.path(plots, "ants_never_quit.png"), p, width = 10, height = 12.5, dpi = 216,
       device = ragg::agg_png, bg = sky)
