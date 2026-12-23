# Africa Is Coming Online, but Most People Are Still Offline

An explanatory data visualisation built in R with the `tidyverse` and `ggtext`, in the same light style as [Toyota Diesel](../Toyota%20Diesel). It compares the share of people using the Internet in each ITU region in 2020 and 2026. Africa rose from 27% to 42%, yet it is still the only region where most people are offline. 2020 is the grey baseline and 2026 is blue throughout.

![Africa is coming online, but most people are still offline](Plots/internet_use_by_region.png)

---

## What the graphic shows

| Panel | Meaning |
|---|---|
| **Headline** | Africa is coming online, but most people are still offline |
| **Dumbbells** | One row per ITU region plus the world: grey open dot for 2020, blue dot for 2026, on a 0-100% axis |
| **Half online** | A dotted guide at 50%. Africa is the only row that ends left of it |
| **Change** | The gain from 2020 to 2026 in percentage points, computed in the script |

---

## Folder structure

```
Internet Use Africa/
├── README.md
├── Code/
│   └── internet_use_by_region.R   # builds the graphic
└── Plots/
    └── internet_use_by_region.png # 3200 × 1800 px output (16:9)
```

---

## Requirements

- R ≥ 4.1 (uses the native pipe `|>`)
- ggplot2 ≥ 3.4.0 (for the `linewidth` argument)

Install the packages:

```r
install.packages(c("tidyverse", "ggtext", "ragg", "systemfonts"))
```

**Optional font:** the script uses [Inter](https://rsms.me/inter/) when it is installed, and falls back to the system `sans` font otherwise. Restart R after installing a font.

---

## Usage

Set your working directory to this folder, create a `Plots/` folder if it is not there, then run:

```r
dir.create("Plots", showWarnings = FALSE)
source("Code/internet_use_by_region.R")
```

The script writes **`Plots/internet_use_by_region.png`**: 3200 × 1800 px (16:9), rendered with `ragg` for crisp text. That size suits the X/Twitter timeline.

### Configuration

| Setting | Where | Effect |
|---|---|---|
| `d` | Data | Region and the 2020 and 2026 shares. Add a row to add a region |
| `ink`, `blue`, `gray`, `light`, `bg` | Look | Text, 2026 accent, 2020 baseline, track and background colours |
| `title`, `subtitle`, `caption` | Look | Headline and caption text, written as `ggtext` markdown |
| `ggsave()` | End of script | Output size, resolution and file name |

---

## Source

ITU, *Measuring digital development: Facts and Figures 2026*, chart "Percentage of individuals using the Internet by region, 2020-2026" ([report](https://www.itu.int/ff2026)).

| Region | 2020 | 2026 |
|---|---|---|
| Europe | 84% | 93% |
| CIS | 80% | 93% |
| Americas | 80% | 87% |
| Asia-Pacific | 59% | 80% |
| World | 60% | 76% |
| Arab States | 60% | 74% |
| Africa | 27% | 42% |

---

## Author

Graphic by **[@RProDigest](https://x.com/RProDigest)** on X, created with the tidyverse metapackage on 23 December 2026.
