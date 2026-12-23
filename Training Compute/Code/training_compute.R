# ------------------------------------------------------------------
# "Training compute doubles every N months" — Twitter/X visual of
# Epoch AI's open data on notable AI models since 2010.
#
# Same build as "Why go deep?": text and stat panels are rows in a
# tibble on a 1600 x 900 px canvas; the scatter is a real ggplot2
# chart printed into its own viewport, as in the ggsql graphic.
# The doubling time and growth per year are fitted here from the data,
# so the numbers change when Epoch AI updates the dataset.
# Output: 16:9 PNG at 2x (3200 x 1800) for crisp rendering on X.
# By @RProdigest
# 23rd December 2026
# ------------------------------------------------------------------

# Make sure \u glyphs (·, →, —, ×) render. Windows (R >= 4.2) and macOS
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
sql_ink  <- "#C6CED8"

installed <- systemfonts::system_fonts()$family
sans <- if ("Inter" %in% installed) "Inter" else "sans"
mono <- if ("DejaVu Sans Mono" %in% installed) "DejaVu Sans Mono" else "mono"

W <- 1600; H <- 900
pt <- function(px) px / .pt   # ggplot text size from px (device res = 72)

# ---- 0. Data: Epoch AI, "Data on AI Models" (CC BY) ---------------
# Updated daily: https://epoch.ai/data/all_ai_models.csv
# Notable models are the rows with an entry in "Notability criteria".
epoch_url  <- "https://epoch.ai/data/all_ai_models.csv"
downloaded <- Sys.Date()
raw <- read_csv(epoch_url, show_col_types = FALSE, guess_max = 10000)

models <- raw |>
  transmute(
    model   = Model,
    date    = as.Date(`Publication date`),
    compute = suppressWarnings(as.numeric(`Training compute (FLOP)`)),
    notable = !is.na(`Notability criteria`) & `Notability criteria` != ""
  ) |>
  filter(notable, !is.na(compute), compute > 0, !is.na(date),
         date >= as.Date("2010-01-01")) |>
  mutate(yr = decimal_date(date))

# ---- 1. Fit: log10(FLOP) against date ----------------------------
fit        <- lm(log10(compute) ~ yr, data = models)
slope      <- coef(fit)[["yr"]]              # decades of FLOP per year
per_year   <- 10^slope                       # growth factor per year
doubling_m <- 12 * log10(2) / slope          # months to double

trend <- tibble(yr = seq(min(models$yr), max(models$yr), length.out = 100)) |>
  mutate(compute = 10^predict(fit, newdata = pick(yr)),
         date    = date_decimal(yr) |> as.Date())

# ---- 2. Milestones to label (skipped if a name is not found) ------
milestones <- tribble(
  ~pattern,              ~label,
  "^AlexNet$",           "AlexNet",
  "^ResNet-152",         "ResNet-152",
  "^Transformer$",       "Transformer",
  "^GPT-3 175B",         "GPT-3",
  "^GPT-4$",             "GPT-4",
  "^Gemini 1.0 Ultra$",  "Gemini 1.0 Ultra"
) |>
  mutate(hit = map(pattern, \(p) models |>
                     filter(str_detect(model, p)) |>
                     slice_max(compute, n = 1, with_ties = FALSE))) |>
  unnest(hit)

# ---- 3. The scatter (printed into its own viewport) ---------------
scatter <- ggplot(models, aes(x = date, y = compute)) +
  geom_point(colour = ink_mute, alpha = 0.55, size = 1.4, stroke = 0) +
  geom_line(data = trend, colour = accent, linewidth = 1) +
  geom_point(data = milestones, shape = 21, fill = bg, colour = accent,
             size = 2.6, stroke = 1.1) +
  geom_text(data = milestones, aes(x = date - 60, label = label),
            hjust = 1, vjust = 0, nudge_y = 0.12, family = sans,
            size = 3.6, colour = ink) +
  scale_y_log10(labels = scales::label_log()) +
  scale_x_date(date_breaks = "2 years", date_labels = "%Y") +
  labs(x = NULL, y = "Training compute (FLOP)") +
  theme_minimal(base_family = sans, base_size = 11) +
  theme(
    plot.background  = element_rect(fill = bg, colour = NA),
    panel.background = element_rect(fill = bg, colour = NA),
    panel.grid.major = element_line(colour = rule, linewidth = 0.3),
    panel.grid.minor = element_blank(),
    axis.text  = element_text(colour = ink_mute, size = 10),
    axis.title = element_text(colour = ink_mute, size = 10),
    plot.margin = margin(2, 4, 2, 2)
  )

# ---- 4. Free text blocks -----------------------------------------
fmt1 <- function(x) formatC(x, format = "f", digits = 1)

sub_txt <- str_wrap(
  "Every dot is a notable AI model in Epoch AI's open data, on a log scale. AlexNet, the 2012 result in “Why go deep?”, is labelled for reference.",
  width = 46
)
n_txt   <- str_wrap("notable models since 2010 with a training compute estimate in Epoch AI's data.", width = 36)
yr_txt  <- str_wrap("growth in training compute per year, from a straight line fitted to log10(FLOP) against date.", width = 36)
dbl_txt <- str_wrap("months for training compute to double on that fitted trend.", width = 36)

texts <- tribble(
  ~x,   ~y,  ~label,                                         ~size, ~family, ~face,   ~colour,  ~hjust, ~vjust, ~lh,
  72,   72,  "EPOCH AI  ·  NOTABLE AI MODELS",               14,    mono,    "plain", accent,   0,      1,      1,
  72,   104, paste0("Training compute\ndoubles every\n", fmt1(doubling_m), " months."),
                                                             52,    sans,    "bold",  ink,      0,      1,      1.02,
  72,   300, sub_txt,                                        19,    sans,    "plain", ink_soft, 0,      1,      1.45,
  72,   532, "SINCE 2010  ·  MODELS",                        13,    mono,    "plain", ink_mute, 0,      1,      1,
  572,  532, "FITTED TREND  ·  PER YEAR",                    13,    mono,    "plain", ink_mute, 0,      1,      1,
  1072, 532, "DOUBLING TIME",                                13,    mono,    "plain", ink_mute, 0,      1,      1,
  72,   650, format(nrow(models), big.mark = ","),           72,    sans,    "bold",  accent,   0,      0,      1,
  572,  650, paste0(fmt1(per_year), "×"),                    72,    sans,    "bold",  accent,   0,      0,      1,
  1072, 650, fmt1(doubling_m),                               72,    sans,    "bold",  accent,   0,      0,      1,
  72,   672, n_txt,                                          17,    sans,    "plain", ink_soft, 0,      1,      1.45,
  572,  672, yr_txt,                                         17,    sans,    "plain", ink_soft, 0,      1,      1.45,
  1072, 672, dbl_txt,                                        17,    sans,    "plain", ink_soft, 0,      1,      1.45,
  72,   858, paste0("Source: Epoch AI, “Data on AI Models” (CC BY), epoch.ai  ·  downloaded ",
                    format(downloaded, "%d %b %Y")),         13,    sans,    "plain", "#6B7684", 0, 0.5, 1,
  1528, 858, "Created by @RProdigest using the tidyverse metapackage  ·  23.12.2026", 13, sans, "plain", "#8A95A3", 1, 0.5, 1
)

# ---- 5. Compose ----------------------------------------------------
p <- ggplot() +
  # dividers
  annotate("segment", x = 72, xend = 1528, y = 500, yend = 500, colour = rule, linewidth = 0.4) +
  annotate("segment", x = c(540, 1040), xend = c(540, 1040), y = 525, yend = 790,
           colour = rule, linewidth = 0.4) +
  annotate("text", x = 640, y = 72, label = "TRAINING COMPUTE OF NOTABLE MODELS  ·  LOG SCALE",
           family = mono, size = pt(13), colour = ink_mute, hjust = 0, vjust = 1) +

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
out <- file.path(plots_dir, "training_compute.png")
agg_png(out, width = W * 2, height = H * 2, res = 72 * 2, background = bg)
print(p)
# The scatter is printed into its own viewport on the same canvas, in canvas
# px, as in the ggsql graphic.
inset_box <- c(x0 = 630, x1 = 1530, y0 = 92, y1 = 480)   # px, y measured from the top
print(scatter, newpage = FALSE, vp = grid::viewport(
  x = inset_box[["x0"]] / W, y = 1 - inset_box[["y1"]] / H,
  width  = (inset_box[["x1"]] - inset_box[["x0"]]) / W,
  height = (inset_box[["y1"]] - inset_box[["y0"]]) / H,
  just = c("left", "bottom")))
invisible(dev.off())
message("Saved: ", normalizePath(out))
message(sprintf("Fit since 2010: %.2fx per year, doubling every %.1f months (n = %d)",
                per_year, doubling_m, nrow(models)))
