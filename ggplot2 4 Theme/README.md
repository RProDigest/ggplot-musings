# ggplot2 4.0: Style Lives in the Theme

An explanatory data visualisation built in R with the `tidyverse`, a companion to [ggsql](../ggsql) in the same code-ladder style. It sets ggplot2 3.5 code beside the 4.0 way, line by line, for theme colours, layer defaults, palettes, axis tweaks and labels.

---

## What the graphic shows

| Panel | Meaning |
|---|---|
| **Headline** | ggplot2 4.0 moves more styling into the theme |
| **Code ladder** | Five roles, each with the 3.5 code on the left and the 4.0 code on the right: `paper`/`ink`/`accent`, accent as a layer default, `palette.colour.discrete`, `theme_sub_axis_x()` and `labs(dictionary = )` |
| **The chart** | The penguins scatter styled the 4.0 way: dark `paper`, Okabe-Ito through the theme palette, labels from a dictionary |
| **What else is new** | S7 classes, theme palettes, finer boxplot and violin styling, `stat_manual()` and `stat_connect()` |

---

## Folder structure

```
ggplot2 4 Theme/
├── README.md
├── Code/
│   └── ggplot2_4_theme.R
└── Plots/
    └── ggplot2_4_theme.png   # 3200 × 1800 px output (16:9), created when you run the script
```

---

## Requirements

- R ≥ 4.1 (uses the native pipe `|>` and the `\(x)` lambda syntax)
- ggplot2 ≥ 4.0.0 (the inset chart uses 4.0 features)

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
source("Code/ggplot2_4_theme.R")
```

The script writes **`Plots/ggplot2_4_theme.png`**: a 1600 × 900 px layout rendered at 2× (3200 × 1800 px, 16:9) with `ragg` for crisp text. That size suits the X/Twitter timeline.

On R < 4.5 also `install.packages("palmerpenguins")`.

### Configuration

| Setting | Where | Effect |
|---|---|---|
| `accent`, `bg`, `ink`, `ink_soft`, `ink_mute`, `okabe` | Palette & type | Colours, as in ggsql |
| `rows` | Section 1 | Roles and the 3.5 and 4.0 code lines |
| `inset` | Section 2 | The chart drawn the 4.0 way |
| `more`, `texts` | Sections 3 and 4 | Free text blocks |

---

## Sources

- Tidyverse blog, [ggplot2 4.0.0](https://tidyverse.org/blog/2025/09/ggplot2-4-0-0/), Teun van den Brand (11 September 2025)
- [ggplot2 changelog](https://ggplot2.tidyverse.org/news/)

---

## Author

Graphic by **[@RProDigest](https://x.com/RProDigest)** on X, created with the tidyverse metapackage on 23 December 2026.
