# 790 Million People in Sub-Saharan Africa Have a Signal and Still Don't Use Mobile Internet

An explanatory data visualisation built in R with the `tidyverse`, in the light style of [Toyota Diesel](../Toyota%20Diesel). Where [Internet Use Africa](../Internet%20Use%20Africa) and [5G Coverage](../5G%20Coverage) show how many people are online and how far networks reach, this one splits each region's population into three: connected, covered but not using mobile internet (the usage gap), and outside coverage (the coverage gap).

![790 million people in Sub-Saharan Africa have a signal and still don't use mobile internet](Plots/usage_gap.png)

---

## ggplot2 extensions used

From the [ggplot2 extensions gallery](https://exts.ggplot2.tidyverse.org/gallery/), in the spirit of Cédric Scherer's talks on ggplot2 extensions.

| Package | What it does here |
|---|---|
| [`ggpattern`](https://cran.r-project.org/package=ggpattern) | Stripes the usage-gap segments (`geom_rect_pattern()`) |
| [`ggforce`](https://cran.r-project.org/package=ggforce) | Outlines the Sub-Saharan Africa row (`geom_mark_rect()`) |
| [`ggtext`](https://cran.r-project.org/package=ggtext) | Coloured key in the subtitle and a wrapped title (`element_textbox_simple()`) |

---

## What the graphic shows

| Panel | Meaning |
|---|---|
| **Headline** | 790 million people in Sub-Saharan Africa live under mobile broadband coverage but don't use mobile internet |
| **Bars** | Each region's 2024 population as 100%: connected, usage gap, coverage gap. The world is on top, then regions from most to least connected |
| **Sub-Saharan Africa** | 25% connected, 65% usage gap, 10% coverage gap: the widest usage gap of any region |
| **World** | 58% connected, 38% usage gap, 4% coverage gap |

---

## Data notes

Middle East & North Africa and South Asia are both 46% connected, with usage gaps of 51% and 50%. The figure's text layout is hard to read by machine, so both rows were checked elsewhere: GSMA's *Trends in Mobile Internet Connectivity* 2025 (p. 22) starts both regions at 46%, and GSMA's *The Mobile Economy Middle East and North Africa 2025* gives 46%, 51% and 3%.

---

## Folder structure

```
Usage Gap/
├── README.md
├── Code/
│   └── usage_gap.R
└── Plots/
    └── usage_gap.png   # 3200 × 1800 px output (16:9)
```

---

## Requirements

- R ≥ 4.1 (uses the native pipe `|>` and the `\(x)` lambda syntax)
- ggplot2 ≥ 3.5.0

Install the packages:

```r
install.packages(c("tidyverse", "ggpattern", "ggforce", "ggtext", "ragg", "systemfonts"))
```

**Optional fonts:** the script uses [Inter](https://rsms.me/inter/) when installed, and falls back to the system fonts otherwise. Restart R after installing a font.

---

## Usage

Set your working directory to this folder, then run:

```r
dir.create("Plots", showWarnings = FALSE)
source("Code/usage_gap.R")
```

The script writes **`Plots/usage_gap.png`**: 3200 × 1800 px (16:9), saved with `ragg`. That size suits the X/Twitter timeline.

---

## Source

GSMA, [*The State of Mobile Internet Connectivity 2025*](https://www.gsma.com/somic/), Overview Report, Figure 4, "State of mobile internet connectivity by region, 2024" (p. 13).

---

## Draft post for X

```
In Sub-Saharan Africa, the signal isn't the main problem.

Only 10% of people live outside mobile broadband coverage. 65%, about 790 million people, have a signal and still don't use mobile internet (GSMA, 2024).

Built in #rstats with #ggplot2 and ggpattern.
```

---

## Author

Graphic by **[@RProDigest](https://x.com/RProDigest)** on X, created with the tidyverse metapackage on 26 December 2026.
