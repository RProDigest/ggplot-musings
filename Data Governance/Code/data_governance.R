# The 4Ps of data governance: outline temple, after the original chart
# By @RProDigest
# install.packages(c("ggplot2", "ragg", "systemfonts"))
# Redrawn from a UNESCO and Said Business School, University of Oxford course
# Framework: https://unesdoc.unesco.org/ark:/48223/pf0000394518
library(ggplot2)

# ---- Style: colours sampled from the original --------------------------------
navy  <- "#012148"
grey  <- "#667A90"
white <- "#FFFFFF"
# Uses Inter (free, rsms.me/inter) when installed, otherwise Arial
font  <- if ("Inter" %in% systemfonts::system_fonts()$family) "Inter" else "Arial"

# ---- Content -----------------------------------------------------------------
pillars <- data.frame(
  title  = c("Purpose", "Principles", "People and\nProcesses",
             "Policies,\nPractices and\nTechnologies"),
  detail = c("Define what\nthe data\nshould help\nachieve.",
             "Protect\nprivacy, act\nfairly, stay\naccountable.",
             "Assign\nresponsibility\nfor every\nstep.",
             "Set access,\nstorage and\nretention\nrules."),
  colour = c("#96BBB7", "#CCABC8", "#FFD101", "#C02654"),
  x1     = 268.5 + 270.5 * 0:3
)
pillars$x2  <- pillars$x1 + 240.5
pillars$mid <- (pillars$x1 + pillars$x2) / 2

# ---- Helpers: units are the original chart's pixels, y runs downwards --------
xlim <- c(178, 1438); ylim <- c(950, 5)
unit_in <- 10 / diff(xlim)                            # inches per unit
stroke  <- 6.5 * unit_in * 96 / .pt                   # outline thickness
frame <- function(x1, x2, y1, y2, col)                # polygons keep corners sharp
  Map(function(a, b, k)
    annotate("polygon", x = c(a, b, b, a), y = c(y1, y1, y2, y2),
             fill = navy, colour = k, linewidth = stroke, linejoin = "mitre"),
    x1, x2, col)
txt <- function(x, y, label, px, col = white, bold = FALSE, h = .5, lh = 1.12)
  annotate("text", x = x, y = y, label = label, colour = col, family = font,
           fontface = if (bold) "bold" else "plain", size = px * unit_in * 25.4,
           hjust = h, vjust = .5, lineheight = lh)

# ---- Draw --------------------------------------------------------------------
p <- ggplot() +
  # Roof and beam
  annotate("polygon", x = c(222, 808, 1394, 1394, 222),
           y = c(181, 44.5, 181, 204, 204), fill = navy, colour = white,
           linewidth = stroke, linejoin = "mitre") +
  txt(808, 155, "Data Governance", 56, bold = TRUE) +
  frame(222, 1394, 219.5, 242.5, grey) +
  # Pillars: shaft first, then the boxes above and below it
  frame(pillars$x1 + 20.5, pillars$x2 - 20.5, 412, 614, pillars$colour) +
  frame(pillars$x1, pillars$x2, 264, 412, pillars$colour) +
  frame(pillars$x1, pillars$x2, 614, 762, pillars$colour) +
  txt(pillars$mid, 338, pillars$title, 29, bold = TRUE) +
  txt(pillars$mid, 513, pillars$detail, 25, lh = 1.2) +
  # Base
  frame(222, 1394, 780.5, 837.5, grey) +
  # Footer
  txt(219, 895, paste0("Redrawn from a UNESCO and Sa\u00efd Business School, University of Oxford course\n",
                       "Framework: UNESCO et al., Data Governance Toolkit (2025)"), 19, "#B9C6D3", h = 0, lh = 1.25) +
  txt(1397, 895, "@RProDigest", 25, bold = TRUE, h = 1) +
  scale_x_continuous(limits = xlim, expand = c(0, 0)) +
  scale_y_reverse(limits = ylim, expand = c(0, 0)) +
  theme_void() +
  theme(plot.background = element_rect(fill = navy, colour = NA),
        plot.margin = margin(0, 0, 0, 0))

# ---- Export: 4:3 landscape at 2520 x 1890 px ---------------------------------
# Saves into Plots/, whether run from this folder or from inside Code/
plots <- if (basename(getwd()) == "Code") file.path("..", "Plots") else "Plots"
dir.create(plots, showWarnings = FALSE)
ggsave(file.path(plots, "data_governance.png"), p, device = ragg::agg_png,
       width = 10, height = 7.5, units = "in", dpi = 252)
