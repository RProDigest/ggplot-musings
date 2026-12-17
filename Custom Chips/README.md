# Custom Chips: Is It Working?

An explanatory data visualisation built in R with the `tidyverse`. It tells a three-step story about AI chips: big buyers of GPUs are designing their own chips, and three numbers show where that stands so far. Custom chips (Broadcom / ASICs) are amber throughout, and NVIDIA data-center GPUs are blue.

![NVIDIA's customers are becoming its competitors](Plots/custom_chips.png)

---

## What the graphic shows

| Panel | Meaning |
|---|---|
| **Headline** | NVIDIA's customers are becoming its competitors |
| **1. Sales growth in a year** | Broadcom AI chip sales +221% against NVIDIA data-center sales +117%, so custom chips grow about 1.9× faster |
| **2. Quarterly revenue, $B** | Broadcom AI chip sales $16.7B against NVIDIA data-center sales $89.0B, so NVIDIA is still about 5.3× bigger. The quarters and definitions differ, so the size gap is rough |
| **3. Chips shipped per year (forecast)** | Custom AI chips could out-ship data-center GPUs by 2028, crossing near 15 million units. Units, not dollars |
| **Receipts row** | The three quoted statements from Broadcom, NVIDIA and Counterpoint Research, with their dates |

**Note on step 3:** the 2024–2027 line shapes are illustrative, as in the source graphic. Only the 2028 crossing at about 15M units is a published figure. The ratios (221 / 117 and 89.0 / 16.7) are computed in the script.

---

## Folder structure

```
Custom Chips/
├── README.md
├── Code/
│   └── custom_chips.R      # builds the graphic
└── Plots/
    └── custom_chips.png    # 3200 × 1800 px output (16:9)
```

---

## Requirements

- R ≥ 4.1 (uses the native pipe `|>` and the `\(x)` lambda syntax)
- ggplot2 ≥ 3.4.0 (for the `linewidth` argument)

Install the packages:

```r
install.packages(c("tidyverse", "ragg", "systemfonts"))
```

**Optional fonts:** the script uses [Inter](https://rsms.me/inter/) and JetBrains Mono (or DejaVu Sans Mono) when they are installed, and falls back to the system `sans` and `mono` fonts otherwise. Restart R after installing a font.

---

## Usage

Set your working directory to this folder, then run:

```r
source("Code/custom_chips.R")
```

The script writes **`custom_chips.png`** to the current working directory: a 1600 × 900 px layout rendered at 2× (3200 × 1800 px, 16:9) with `ragg` for crisp text. That size suits the X/Twitter timeline. The copy in `Plots/` is that output.

### Configuration

| Setting | Where | Effect |
|---|---|---|
| `custom`, `gpu` | Palette & type | The two side colours: amber for custom chips, blue for NVIDIA GPUs (a colour-blind safe pair) |
| `bg`, `panel_bg`, `card_bg`, `rule`, `ink`, `ink_soft`, `ink_mute` | Palette & type | Background, panel, card, rule and text colours |
| `growth` | Data | Company, label, growth % and revenue for steps 1 and 2 |
| `ship` | Data | Shipment lines for step 3 (illustrative shapes; only the 2028 end point is published) |
| `P` | Panel geometry | x-ranges of the three step panels |
| `agg_png()` | End of script | Output size, resolution and file name |

---

## How it works

The graphic is not a conventional chart. It is a 1600 × 900 px canvas drawn entirely with ggplot2:

- **Data in tibbles.** `growth` holds the two companies' growth and revenue, and `ship` holds the shipment lines. The ratios are computed from them (`speed_x`, `size_x`).
- **Layout is computed with `dplyr`.** `mutate()` works out bar positions and line coordinates; `lead()` turns the shipment points into segments, dashed from 2026 on to mark the forecast.
- **Reusable pieces.** `txt()` places a text block, `step_head()` draws a step's panel and heading, and `purrr::map()` builds the three quote cards in the receipts row.
- **Canvas coordinates.** `Y()` converts top-down pixel positions, as in a design tool, and `pt()` converts px sizes to ggplot text sizes.
- **Portable text rendering.** A short locale check makes the `·`, `×` and `≈` glyphs render on Linux sessions that are not UTF-8.

```
Palette & type   colours, fonts (with fallbacks), px → pt and canvas helpers
Data             growth, revenue and shipment lines; computed ratios
Panel geometry   step panels, bars and line-chart scales
Plot             header, legend, steps 1–3, receipts row, footer
Export           ragg PNG at 2×
```

---

## Source

Video graphic "Custom chips · is it working?" ([YouTube](https://www.youtube.com/watch?v=N4swStWG8XQ)), quoting:

- Broadcom (Sep 2, 2026): Q3 AI semiconductor revenue $16.7B, +221% year over year
- NVIDIA (Aug 26, 2026): Data Center revenue $89.0B, +117% year over year
- Counterpoint Research (Jan 2026): data-center AI server compute ASIC shipments to cross 15 million in 2028, surpassing data-center GPU shipments (units, not dollars)

---

## Author

Graphic by **[@RProDigest](https://x.com/RProDigest)** on X, created with the tidyverse metapackage on 17 December 2026.
