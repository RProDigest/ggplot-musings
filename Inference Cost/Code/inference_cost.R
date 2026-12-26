# ------------------------------------------------------------------
# "GPT-3.5-level AI got 286 times cheaper in 23 months"
# Twitter/X visual (16:9). Light style, as in Toyota Diesel.
# ggplot2 extensions: geomtextpath (label written along the price drop),
# ggrepel (end-point labels), patchwork (inset_element() for the
# "what $1 buys" panel), ggtext (coloured text).
#
# Data: Stanford HAI, AI Index 2025, "AI Index 2025: State of AI in
# 10 Charts", section "Models Become Cheaper to Use":
#   cost of a model scoring the equivalent of GPT-3.5 (64.8%) on MMLU:
#   $20 per million tokens in November 2022,
#   $0.07 per million tokens by October 2024 (Gemini-1.5-Flash-8B),
#   "a more than 280-fold reduction in approximately 18 months";
#   "Depending on the task, LLM inference prices have fallen anywhere
#   from 9 to 900 times per year."
# The fold change, the months between the two dates and tokens per
# dollar are computed here. Note: the HAI text says "approximately 18
# months", but November 2022 to October 2024 is 23 months, so the
# headline uses the months computed from the two dates.
# Output: PNG at 3200 x 1800.
#
# By @RProDigest · 26.12.2026
# ------------------------------------------------------------------

if (!l10n_info()$`UTF-8`) {
  for (loc in c("C.UTF-8", "en_US.UTF-8", "en_ZA.UTF-8", "English_United States.utf8")) {
    if (suppressWarnings(Sys.setlocale("LC_CTYPE", loc)) != "") break
  }
}
library(tidyverse)
library(ggtext)        # markdown text
library(geomtextpath)  # text along a segment
library(ggrepel)       # labels that avoid each other
library(patchwork)     # inset_element()

# ---- Data ------------------------------------------------------------------
# Months only are given, so each point sits on the 1st of its month.
price <- tribble(
  ~date,                 ~usd_per_m, ~who,
  as.Date("2022-11-01"),  20,        "GPT-3.5-level model\nNov 2022 · $20 per million tokens",
  as.Date("2024-10-01"),  0.07,      "Gemini-1.5-Flash-8B\nOct 2024 · $0.07 per million tokens"
)

fold   <- price$usd_per_m[1] / price$usd_per_m[2]            # ~286
n_months <- lubridate::interval(price$date[1], price$date[2]) %/% lubridate::period(1, "month")

drop <- tibble(x = price$date[1], xend = price$date[2],
               y = price$usd_per_m[1], yend = price$usd_per_m[2],
               label = sprintf("%.0f× cheaper", fold))

per_dollar <- tibble(
  when   = c("Nov 2022", "Oct 2024"),
  tokens = 1e6 / price$usd_per_m
) |>
  mutate(when = fct_rev(fct_inorder(when)),
         lab  = if_else(tokens >= 1e6,
                        sprintf("%.1f million tokens", tokens / 1e6),
                        sprintf("%s tokens", scales::comma(tokens))))

# ---- Look ------------------------------------------------------------------
ink   <- "#1B1E21"
blue  <- "#216ECB"
gray  <- "#8A8F93"
light <- "#E7EAEC"
bg    <- "#FBFBFA"
installed <- systemfonts::system_fonts()$family
font  <- if ("Inter" %in% installed) "Inter" else "sans"

title <- sprintf(
  "GPT-3.5-level AI got <span style='color:%s'>%.0f times cheaper</span> in %d months",
  blue, fold, as.integer(n_months)
)
subtitle <- paste0(
  "Price per million tokens for the cheapest model scoring at least GPT-3.5's 64.8% on MMLU (log scale).<br>",
  "Across tasks, the AI Index finds LLM prices falling anywhere from 9 to 900 times a year."
)
caption <- paste0(
  "<b>Source:</b> Stanford HAI, AI Index 2025, \"State of AI in 10 Charts\" (Models Become Cheaper to Use). ",
  "Fold change and tokens per dollar computed here.",
  "<br><b>Plotted by @RProDigest</b> &nbsp;·&nbsp; 26.12.2026"
)

# ---- Main plot ---------------------------------------------------------------
p_main <- ggplot(price, aes(date, usd_per_m)) +
  # the drop, labelled along the line itself (geomtextpath)
  geom_textsegment(data = drop,
                   aes(x = x, xend = xend, y = y, yend = yend, label = label),
                   inherit.aes = FALSE, colour = blue, linewidth = 1.3,
                   size = 6, family = font, fontface = "bold",
                   vjust = -0.5, hjust = 0.42) +
  geom_point(shape = 21, fill = blue, colour = "white", size = 6, stroke = 2) +
  geom_text_repel(aes(label = who), family = font, size = 4.4, colour = ink,
                  lineheight = 1.05, hjust = 0, direction = "y",
                  nudge_x = c(40, -260), nudge_y = c(0.25, -0.35),
                  segment.colour = gray, segment.size = 0.35,
                  box.padding = 0.6, seed = 26) +
  scale_y_log10(limits = c(0.02, 60), breaks = c(0.1, 1, 10),
                labels = c("$0.10", "$1", "$10")) +
  scale_x_date(limits = as.Date(c("2022-07-01", "2025-02-01")),
               date_breaks = "6 months", date_labels = "%b %Y",
               expand = expansion(0)) +
  labs(x = NULL, y = "US$ per million tokens") +
  theme_minimal(base_family = font, base_size = 15) +
  theme(
    plot.background  = element_rect(fill = bg, colour = NA),
    panel.background = element_rect(fill = bg, colour = NA),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    panel.grid.major.y = element_line(colour = "#ECEEF0", linewidth = 0.4),
    axis.text        = element_text(colour = gray, size = 12.5),
    axis.title.y     = element_text(colour = "#4A4F54", size = 13, margin = margin(r = 8))
  )

# ---- Inset: what $1 buys -----------------------------------------------------
p_inset <- ggplot(per_dollar, aes(tokens, when)) +
  geom_col(aes(fill = when), width = 0.55) +
  geom_text(aes(label = lab), hjust = -0.06, family = font, fontface = "bold",
            size = 4, colour = ink) +
  scale_fill_manual(values = c(`Nov 2022` = light, `Oct 2024` = blue), guide = "none") +
  scale_x_continuous(limits = c(0, max(per_dollar$tokens) * 1.75), expand = expansion(0)) +
  labs(title = "What $1 buys") +
  theme_void(base_family = font) +
  theme(
    plot.background = element_rect(fill = "white", colour = light, linewidth = 0.6),
    plot.title  = element_text(face = "bold", size = 12.5, colour = ink, margin = margin(b = 6)),
    axis.text.y = element_text(colour = gray, size = 11, hjust = 1, margin = margin(r = 4)),
    plot.margin = margin(10, 12, 10, 12)
  )

# ---- Compose -----------------------------------------------------------------
p <- p_main +
  inset_element(p_inset, left = 0.56, bottom = 0.56, right = 0.99, top = 0.98) +
  plot_annotation(
    title = title, subtitle = subtitle, caption = caption,
    theme = theme(
      plot.background = element_rect(fill = bg, colour = NA),
      plot.title    = element_markdown(family = font, face = "bold", size = 27,
                                       colour = ink, margin = margin(b = 8)),
      plot.subtitle = element_markdown(family = font, size = 14.5, colour = "#4A4F54",
                                       lineheight = 1.35, margin = margin(b = 14)),
      plot.caption  = element_markdown(family = font, size = 11, colour = gray,
                                       hjust = 0, lineheight = 1.35,
                                       margin = margin(t = 14)),
      plot.title.position   = "plot",
      plot.caption.position = "plot",
      plot.margin   = margin(30, 40, 22, 30)
    )
  )

# ---- Export ------------------------------------------------------------------
# Saves into Plots/ whether you run it from the project folder or from Code/
plots_dir <- if (dir.exists("Plots")) "Plots" else if (dir.exists("../Plots")) "../Plots" else "."
out <- file.path(plots_dir, "inference_cost.png")
# 12 x 6.75 in at 800/3 dpi = 3200 x 1800 px (16:9 for X/Twitter)
ggsave(out, p, width = 12, height = 6.75, dpi = 800 / 3,
       device = ragg::agg_png, bg = bg)
message("Saved: ", normalizePath(out))
