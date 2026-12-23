# 5G Reaches 59% of the World. Africa: 15%.

An explanatory data visualisation built in R with the `tidyverse`, in the same dark 1600 × 900 style as [Why go Deep](../Why%20go%20Deep). It shows how far 5G reaches in each ITU region, how far apart high-income and low-income countries are, and the 282 million people who have no mobile broadband at all.

![5G Reaches 59% of the World. Africa: 15%.](Plots/5g_coverage_by_region.png)

---

## What the graphic shows

| Panel | Meaning |
|---|---|
| **Headline** | 5G covers 59% of the world's population, but 15% in Africa |
| **5G coverage by region** | Share of the population covered by 5G: Europe 78%, Asia-Pacific 73%, Americas 68%, Arab States 27%, Africa 15%, CIS 10%, with a dotted line at the world's 59% |
| **By income group** | High-income countries 86% against low-income countries 4% |
| **282M** | About 3% of the world, roughly 282 million people, have no mobile broadband network. Just over half of them live in Africa |

---

## Folder structure

```
5G Coverage/
├── README.md
├── Code/
│   └── 5g_coverage_by_region.R
└── Plots/
    └── 5g_coverage_by_region.png   # 3200 × 1800 px output (16:9), created when you run the script
```

---

## Requirements

- R ≥ 4.1 (uses the native pipe `|>` and the `\(x)` lambda syntax)
- ggplot2 ≥ 3.4.0

Install the packages:

```r
install.packages(c("tidyverse", "ragg", "systemfonts"))
```

**Optional fonts:** the script uses [Inter](https://rsms.me/inter/) and DejaVu Sans Mono when they are installed, and falls back to the system `sans` and `mono` fonts otherwise. Restart R after installing a font.

---

## Usage

Set your working directory to this folder, then run:

```r
dir.create("Plots", showWarnings = FALSE)
source("Code/5g_coverage_by_region.R")
```

The script writes **`Plots/5g_coverage_by_region.png`**: a 1600 × 900 px layout rendered at 2× (3200 × 1800 px, 16:9) with `ragg` for crisp text. That size suits the X/Twitter timeline.

### Configuration

| Setting | Where | Effect |
|---|---|---|
| `accent`, `bg`, `ink`, `ink_soft`, `ink_mute` | Palette & type | Colours, as in Why go Deep |
| `regions`, `world_5g` | Section 1 | Coverage by region and the world average |
| `income` | Section 2 | Coverage by income group |
| `texts` | Section 3 | Every free text block |

---

## Source

ITU, *Measuring digital development: Facts and Figures 2026*, "Mobile network coverage" ([page](https://www.itu.int/itu-d/reports/statistics/2026/10/13/ff26-mobile-network-coverage/)). The page dates the 5G figures to 2025.

---

## Author

Graphic by **[@RProDigest](https://x.com/RProDigest)** on X, created with the tidyverse metapackage on 23 December 2026.
