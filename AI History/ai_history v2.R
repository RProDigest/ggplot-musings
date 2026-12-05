################################################################################
# A history of AI through neural networks — social-media edition
# Install once if needed: install.packages(c("ggplot2", "ragg", "systemfonts"))
# Plotted by RProDigest, 5th December 2026
################################################################################

library(ggplot2)

# ---- Data ---------------------------------------------------------------
# Dates follow the supplied lecture notes from Yann LeCun. Rows are milestones, not durations.

events <- read.delim(text = "date|theme|milestone|detail
1940s|Foundations|Neurons as logic gates|McCulloch and Pitts show how networks of threshold units can implement logic.
1947*|Foundations|Learning by association|Hebb proposes that co-activation strengthens the connection between neurons.
1948|Foundations|Feedback and control|Wiener's cybernetics explains how a system can use feedback to regulate itself.
1957|Foundations|The perceptron|Rosenblatt's learning rule adjusts weights in response to classification errors.
Late 1960s|Research shifts|Neural network research loses momentum|Binary thresholds complicate gradient training, and multiplication is costly.
1985|Research shifts|Backpropagation renews interest|Gradients carry information about output error back through multiple layers.
1995|Research shifts|Interest shifts away again|The lecture describes a decline in enthusiasm for neural networks within machine learning.
Early 2010s|Applications|Speech recognition|Gains in recognition accuracy help bring neural networks into commercial speech systems.
2013|Applications|Computer vision|Learned visual features gain ground over features engineered by hand.
2016|Applications|Natural language processing|Neural approaches gain wider adoption for language tasks.",
  sep = "|", quote = "", stringsAsFactors = FALSE)

# ---- Styling -----------------------------------------------------
# Okabe-Ito qualitative palette (colour-blind safe); shapes add a second cue.
palette <- c(Foundations = "#0072B2", "Research shifts" = "#D55E00",
             Applications = "#009E73")
shapes  <- c(Foundations = 21, "Research shifts" = 24, Applications = 22)
bg      <- "#FBFAF7"   # warm off-white reads well in light and dark feeds
ink     <- "#1C1C1C"
ink_2   <- "#4A4A4A"
ink_3   <- "#7A7A7A"
rule    <- "#D9D6CF"

# Use Fira Sans if installed, otherwise fall back to the system sans-serif.
font <- if (requireNamespace("systemfonts", quietly = TRUE) &&
            "Fira Sans" %in% systemfonts::system_fonts()$family) "Fira Sans" else "sans"

# ---- Layout -------------------------------------------------------------
n <- nrow(events)
events$theme <- factor(events$theme, levels = names(palette))
events$x     <- seq_len(n)
events$side  <- ifelse(events$x %% 2 == 1, 1, -1)   # alternate above / below
events$stem  <- events$side * 1.0                  # where the stem ends
wrap <- function(s, w) vapply(strwrap(s, w, simplify = FALSE), paste, "", collapse = "\n")
events$milestone_w <- wrap(events$milestone, 22)
events$detail_w    <- wrap(events$detail, 28)

# Era bands: contiguous blocks of the same theme

eras <- do.call(rbind, lapply(split(events, events$theme), function(d)
  data.frame(theme = d$theme[1], xmin = min(d$x) - .5, xmax = max(d$x) + .5)))
eras$mid   <- (eras$xmin + eras$xmax) / 2
eras$label <- toupper(eras$theme)

# Stack title and blurb with a constant gap, whatever their line counts

lines_of <- function(x) lengths(regmatches(x, gregexpr("\n", x))) + 1
lh_detail <- .185; lh_title <- .215; gap <- .14; pad <- .26
events$n_det <- lines_of(events$detail_w)
events$n_ms  <- lines_of(events$milestone_w)
above <- events[events$side == 1, ]
above$y_det <- above$stem + pad
above$y_ms  <- above$y_det + above$n_det * lh_detail + gap
below <- events[events$side == -1, ]
below$y_ms  <- below$stem - pad
below$y_det <- below$y_ms - below$n_ms * lh_title - gap

# ---- Plot ---------------------------------------------------------------

p <- ggplot() +
  # era bands and labels
  geom_rect(data = eras, aes(xmin = xmin, xmax = xmax, ymin = -3.0, ymax = 3.75,
                             fill = theme), alpha = .06, colour = NA) +
  geom_segment(data = eras, aes(x = xmin + .08, xend = xmax - .08, y = 3.62, yend = 3.62,
                                colour = theme), linewidth = 1.6, lineend = "round") +
  geom_text(data = eras, aes(x = mid, y = 3.38, label = label, colour = theme),
            family = font, fontface = "bold", size = 4.2) +
  # spine
  annotate("segment", x = .55, xend = n + .45, y = 0, yend = 0,
           colour = ink_3, linewidth = .7) +
  annotate("segment", x = n + .3, xend = n + .48, y = 0, yend = 0, colour = ink_3,
           linewidth = .7, arrow = arrow(length = unit(7, "pt"), type = "closed")) +
  # stems
  geom_segment(data = events, aes(x = x, xend = x, y = 0, yend = stem, colour = theme),
               linewidth = .6, linetype = "22") +
  # markers (surface ring keeps them crisp on the spine)
  geom_point(data = events, aes(x = x, y = 0, fill = theme, shape = theme),
             size = 5.2, colour = bg, stroke = 1.6) +
  # date pill at the stem end
  geom_label(data = events, aes(x = x, y = stem, label = date, fill = theme),
             colour = "white", family = font, fontface = "bold", size = 4.1,
             linewidth = 0, label.r = unit(6, "pt"),
             label.padding = unit(5, "pt")) +
  # above: milestone then detail, stacked upward from the pill
  geom_text(data = above, aes(x = x, y = y_det, label = detail_w),
            family = font, size = 3.7, colour = ink_2, vjust = 0, lineheight = .95) +
  geom_text(data = above, aes(x = x, y = y_ms, label = milestone_w),
            family = font, fontface = "bold", size = 4.5, colour = ink, vjust = 0,
            lineheight = .9) +
  # below: milestone then detail, stacked downward from the pill
  geom_text(data = below, aes(x = x, y = y_ms, label = milestone_w),
            family = font, fontface = "bold", size = 4.5, colour = ink, vjust = 1,
            lineheight = .9) +
  geom_text(data = below, aes(x = x, y = y_det, label = detail_w),
            family = font, size = 3.7, colour = ink_2, vjust = 1, lineheight = .95) +
  scale_colour_manual(values = palette, guide = "none") +
  scale_fill_manual(NULL, values = palette) +
  scale_shape_manual(NULL, values = shapes) +
  scale_x_continuous(limits = c(.4, n + .6), expand = c(0, 0)) +
  scale_y_continuous(limits = c(-3.05, 3.8), expand = c(0, 0)) +
  coord_cartesian(clip = "off") +
  labs(
    title = "From threshold logic to deep learning",
    subtitle = paste0("Ten milestones in the history of AI through neural networks: ",
                      "two waves of enthusiasm, two retreats, then breakthroughs in speech, vision and language"),
    tag = "Plotted by @RProDigest",
    caption = paste0(
      "Source: Yann LeCun, Motivation of Deep Learning, and Its History and Inspiration (lecture notes).  ",
      "\n*1947 is the date the notes attribute to Hebb's idea. Spacing shows sequence, not elapsed time.")
  ) +
  theme_void(base_family = font) +
  theme(
    plot.background  = element_rect(fill = bg, colour = NA),
    plot.title       = element_text(size = 30, face = "bold", colour = ink,
                                    margin = margin(b = 6)),
    plot.subtitle    = element_text(size = 14.5, colour = ink_2, margin = margin(b = 14)),
    plot.title.position = "plot",
    plot.caption     = element_text(size = 9.5, colour = ink_3, hjust = 0,
                                    margin = margin(t = 14)),
    plot.caption.position = "plot",
    plot.tag         = element_text(size = 13, face = "bold", colour = ink, hjust = 1),
    plot.tag.position = c(.982, .032),
    legend.position  = "none",
    plot.margin      = margin(28, 36, 22, 36)
  )


if (interactive()) print(p)

# 16:9 at 3200 x 1800 px — X/Twitter shows this uncropped in the feed
dev <- if (requireNamespace("ragg", quietly = TRUE)) ragg::agg_png else "png"
ggsave("ai_history.png", p, width = 16, height = 9, dpi = 200, bg = bg, device = dev)
ggsave("ai_history.pdf", p, width = 16, height = 9, bg = bg, device = cairo_pdf)
