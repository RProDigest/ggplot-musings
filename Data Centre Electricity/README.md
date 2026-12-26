# Data Centres Are on Course to Use 2.3× the Electricity by 2030

An explanatory data visualisation built in R with the `tidyverse`, in the dark style of [Why go Deep](../Why%20go%20Deep). It shows the IEA's Base Case for data-centre electricity use, where the growth to 2030 goes, and how far apart the United States and Africa are per person.

---

## ggplot2 extensions used

From the [ggplot2 extensions gallery](https://exts.ggplot2.tidyverse.org/gallery/), in the spirit of Cédric Scherer's talks on ggplot2 extensions.

| Package | What it does here |
|---|---|
| [`patchwork`](https://cran.r-project.org/package=patchwork) | Three panels under one title |
| [`ggfx`](https://cran.r-project.org/package=ggfx) | Outer glow on the 2030 bar (`with_outer_glow()`) |
| [`ggtext`](https://cran.r-project.org/package=ggtext) | Markdown title, subtitle and caption |

---

## What the graphic shows

| Panel | Meaning |
|---|---|
| **Headline** | 945 TWh in 2030 against 415 TWh in 2024, a ratio of 2.3 computed in the script |
| **World data centres** | About 415 TWh in 2024 (about 1.5% of world electricity) and about 945 TWh in 2030 (just under 3%) |
| **Where the extra TWh go** | United States +240, China +175, Europe +45, Japan +15, and the rest of the world +55, which is computed as the remainder |
| **Per person, 2024** | About 540 kWh in the United States against less than 1 kWh in Africa |

---

## Check before posting

"Rest of world" (+55 TWh) isn't an IEA figure: it's the total growth minus the four regions the IEA names, and the chart marks it with an asterisk. The IEA calls the 2030 figure a doubling; 945 / 415 is 2.3.

---

## Folder structure

```
Data Centre Electricity/
├── README.md
├── Code/
│   └── data_centre_electricity.R
└── Plots/
    └── data_centre_electricity.png   # 3200 × 1800 px output (16:9), created when you run the script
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
source("Code/data_centre_electricity.R")
```

The script writes **`Plots/data_centre_electricity.png`**: 3200 × 1800 px (16:9), saved with `ragg`. That size suits the X/Twitter timeline. The image isn't in the repo yet; it's added once the script has been run.

---

## Source

IEA (2025), [*Energy and AI*](https://www.iea.org/reports/energy-and-ai), chapter "Energy demand from AI", Base Case.

---

## Draft post for X

```
Data centres used about 415 TWh in 2024. The IEA's Base Case has them at about 945 TWh by 2030.

The US and China take 78% of that growth. Per person, the US uses about 540 kWh of data-centre power. Africa uses less than 1.

Built in #rstats with #ggplot2, patchwork and ggfx.
```

---

## Author

Graphic by **[@RProDigest](https://x.com/RProDigest)** on X, created with the tidyverse metapackage on 26 December 2026.
