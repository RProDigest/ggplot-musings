# Two-thirds of the World's Mobile Money Moves in Sub-Saharan Africa

An explanatory data visualisation built in R with the `tidyverse`, in the dark style of [Why go Deep](../Why%20go%20Deep) and [5G Coverage](../5G%20Coverage). It compares mobile money transaction value by region in 2025 and shows the world total growing from 2021 to 2025.

---

## ggplot2 extensions used

From the [ggplot2 extensions gallery](https://exts.ggplot2.tidyverse.org/gallery/), in the spirit of Cédric Scherer's talks on ggplot2 extensions.

| Package | What it does here |
|---|---|
| [`patchwork`](https://cran.r-project.org/package=patchwork) | Puts the regional bars and the world trend side by side under one title |
| [`ggfx`](https://cran.r-project.org/package=ggfx) | Adds an outer glow to the Sub-Saharan Africa bar (`with_outer_glow()`) |
| [`ggtext`](https://cran.r-project.org/package=ggtext) | Markdown title, subtitle and caption |

---

## What the graphic shows

| Panel | Meaning |
|---|---|
| **Headline** | Sub-Saharan Africa's share of 2025 transaction value, computed from the six regional totals (67%) |
| **By region** | Transaction value in 2025: Sub-Saharan Africa $1.4 tn, South Asia $304 bn, East Asia & Pacific $277 bn, Middle East & North Africa $62 bn, Latin America & Caribbean $39 bn, Europe & Central Asia $9 bn |
| **World** | Global transaction value a year, 2021 to 2025, ending at $2.1 tn |
| **Subtitle** | Sub-Saharan Africa's 341 million active 30-day accounts are 58% of the six regions' total (computed) |

---

## Check before posting

The 2021 to 2024 world values ($1.1, 1.3, 1.5 and 1.7 tn) were read from the labels of the report's Figure 8, so check them against the PDF. The report's own Africa row gives a 66% share of value; the 67% here is computed from the six regional totals, which add to $2.09 tn.

---

## Folder structure

```
Mobile Money Africa/
├── README.md
├── Code/
│   └── mobile_money_africa.R
└── Plots/
    └── mobile_money_africa.png   # 3200 × 1800 px output (16:9), created when you run the script
```

---

## Requirements

- R ≥ 4.1 (uses the native pipe `|>` and the `\(x)` lambda syntax)
- ggplot2 ≥ 3.5.0

Install the packages:

```r
install.packages(c("tidyverse", "patchwork", "ggfx", "ggtext", "ragg", "systemfonts"))
```

**Optional fonts:** the script uses [Inter](https://rsms.me/inter/) and DejaVu Sans Mono when installed, and falls back to the system fonts otherwise. Restart R after installing a font.

---

## Usage

Set your working directory to this folder, then run:

```r
dir.create("Plots", showWarnings = FALSE)
source("Code/mobile_money_africa.R")
```

The script writes **`Plots/mobile_money_africa.png`**: 3200 × 1800 px (16:9), saved with `ragg`. That size suits the X/Twitter timeline. The image isn't in the repo yet; it's added once the script has been run.

---

## Source

GSMA, [*State of the Industry Report on Mobile Money 2026*](https://www.gsma.com/sotir/) (2025 data): regional table (p. 11), Africa shares (p. 12), Figure 8 (p. 24).

---

## Draft post for X

```
Two-thirds of the world's mobile money moves in Sub-Saharan Africa.

$1.4 trillion of the $2.1 trillion that went through mobile money wallets in 2025, per GSMA. South Asia is next at $304 billion.

Built in #rstats with #ggplot2, patchwork and ggfx.
```

---

## Author

Graphic by **[@RProDigest](https://x.com/RProDigest)** on X, created with the tidyverse metapackage on 26 December 2026.
