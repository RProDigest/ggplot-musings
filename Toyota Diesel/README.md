# Toyota Diesel: the Smaller V6 Out-muscles the V8

An explanatory data visualisation built in R with the `tidyverse` and `ggtext`. It compares Toyota's 3.3L V6 diesel with the 4.5L V8 diesel it replaces: despite two fewer cylinders and 1.2 litres less displacement, the V6 makes more power and more torque. The V6 is blue and the V8, the baseline, is grey throughout.

![The smaller 3.3L V6 diesel out-muscles Toyota's 4.5L V8](Plots/toyota_v6_vs_v8.png)

---

## What the graphic shows

| Panel | Meaning |
|---|---|
| **Headline** | The smaller 3.3L V6 diesel out-muscles Toyota's 4.5L V8 |
| **Power** | 200 kW for the V8 against 227 kW for the V6: **+13.5%** |
| **Torque** | 650 Nm for the V8 against 700 Nm for the V6: **+7.7%** |
| **Scale** | Each track starts at the V8 (0%) and shows the V6's gain on a common percentage axis, so the two metrics compare directly despite different units |

The percentage gains are computed in the script from the four ratings.

---

## Folder structure

```
Toyota Diesel/
├── README.md
├── Code/
│   └── toyota_v6_vs_v8.R      # builds the graphic
└── Plots/
    └── toyota_v6_vs_v8.png    # 3200 × 1800 px output (16:9)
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

Set your working directory to this folder, then run:

```r
source("Code/toyota_v6_vs_v8.R")
```

The script writes **`Plots/toyota_v6_vs_v8.png`**: 3200 × 1800 px (16:9), rendered with `ragg` for crisp text. That size suits the X/Twitter timeline. It also saves into `Plots/` if you run it from inside `Code/`.

### Configuration

| Setting | Where | Effect |
|---|---|---|
| `d` | Data | Metric, unit and the V8 and V6 ratings. Add a row to add a metric |
| `ink`, `blue`, `gray`, `light`, `bg` | Look | Text, V6 accent, V8 baseline, track and background colours |
| `title`, `subtitle`, `caption` | Look | Headline and caption text, written as `ggtext` markdown |
| `ggsave()` | End of script | Output size, resolution and file name |

---

## How it works

- **Data in a tibble.** `d` holds the two engines' ratings; `mutate()` computes each gain and the value labels.
- **A dumbbell on a percentage axis.** Each metric is a rounded grey track from the V8 baseline (0%) to +15%, with a blue segment and dot at the V6's gain, so power and torque share one scale.
- **Coloured words instead of a legend.** `ggtext::element_markdown()` colours the engine names in the headline and the gains in the subtitle to match the marks.
- **Guides under the data.** The dotted +5%, +10% and +15% guides are prepended to `p$layers`, so they sit beneath the tracks.
- **Portable text rendering.** A short locale check makes the `·` and `’` glyphs render on Linux sessions that are not UTF-8.

---

## Source

Video: [YouTube](https://www.youtube.com/watch?v=ml9RhGCtW20). The four figures match Toyota's published ratings:

- 1VD-FTV 4.5L V8 diesel: 200 kW, 650 Nm
- F33A-FTV 3.3L V6 diesel: 227 kW, 700 Nm

---

## Author

Graphic by **[@RProDigest](https://x.com/RProDigest)** on X, created with the tidyverse metapackage on 22 December 2026.
