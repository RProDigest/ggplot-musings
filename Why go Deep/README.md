# Why Go Deep? Because the World Is Compositional

An explanatory data visualisation built in R with the `tidyverse`. It summarises Yann LeCun's lecture *"Evolution and Uses of CNNs and Why Deep Learning?"*: natural data is built in layers of increasing abstraction, and deep networks learn that hierarchy instead of relying on hand-crafted features.

![Why go deep? Because the world is compositional](Plots/why_go_deep_lecun.png)

---

## What the graphic shows

| Panel | Meaning |
|---|---|
| **Headline** | The lecture's core argument: combinations of objects at one layer form the objects at the next |
| **Compositional hierarchy** | Three ladders from raw signal to meaning. Chip colour brightens as abstraction increases |
| &nbsp;&nbsp;Images | Pixels → Edges → Textons → Motifs → Parts → Object |
| &nbsp;&nbsp;Text | Characters → Words → Word groups → Clauses → Sentences → Story |
| &nbsp;&nbsp;Speech | Samples → Bands → Sounds → Phones → Phonemes → Words → Sentences |
| **Networks keep getting deeper** | Layer counts quoted in the lecture: LeNet 7, AlexNet 12, VGG 19, ResNet 50 |
| **2012 result** | AlexNet's 16.4% top-5 error on ImageNet against 25.8% for the best competing system |

---

## Folder structure

```
Why go Deep/
├── README.md
├── Code/
│   └── why_go_deep.R          # builds the graphic
└── Plots/
    └── why_go_deep_lecun.png  # 3200 × 1800 px output (16:9)
```

---

## Requirements

- R ≥ 4.1 (uses the native pipe `|>` and the `\(x)` lambda syntax)
- ggplot2 ≥ 3.4.0 (for the `linewidth` argument)

Install the packages:

```r
install.packages(c("tidyverse", "ragg", "systemfonts"))
```

**Optional fonts:** the script uses [Inter](https://rsms.me/inter/) and DejaVu Sans Mono when they are installed, and falls back to the system `sans` and `mono` fonts otherwise. Restart R after installing a font.

---

## Usage

Set your working directory to this folder, then run:

```r
source("Code/why_go_deep.R")
```

The script writes **`Plots/why_go_deep_lecun.png`**: a 1600 × 900 px layout rendered at 2× (3200 × 1800 px, 16:9) with `ragg` for crisp text. That size suits the X/Twitter timeline. It also saves into `Plots/` if you run it from inside `Code/`.

### Configuration

| Setting | Where | Effect |
|---|---|---|
| `accent` | Palette & type | Main highlight colour. Try `"#F5A524"` (amber) or `"#7C9CFF"` (blue) |
| `bg`, `ink`, `ink_soft`, `ink_mute` | Palette & type | Background and text colours |
| `hierarchy` | Section 1 | Modalities and their levels. Add a row to add a ladder |
| `depth` | Section 2 | Network names and layer counts for the bar panel |
| `texts` | Section 3 | Every free text block: position, size, font, colour, alignment |
| `agg_png()` | Section 5 | Output size, resolution and file name |

---

## How it works

The graphic is not a conventional chart. It is a 1600 × 900 px canvas drawn entirely with ggplot2:

- **Every element is a row in a tibble.** Chips, bars and text blocks are data, so the layout is edited by changing values, not code.
- **Layout is computed with `dplyr`.** `unnest_longer()` expands each modality into its levels, and `mutate()` works out each chip's position, width and colour.
- **Text is placed with `purrr::pmap()`,** which turns each row of `texts` into an `annotate("text", ...)` layer.
- **Canvas coordinates.** `scale_y_reverse()` makes y grow downward, as in a design tool, and `scale_*_identity()` uses the colours stored in the data directly.
- **Portable text rendering.** A short locale check makes the `·`, `→` and `—` glyphs render on Linux sessions that are not UTF-8. Windows (R ≥ 4.2) and macOS need no change.

```
Palette & type   colours, fonts (with fallbacks), px → pt helper
1. Hierarchy     the three compositional ladders
2. Depth         layer counts per network
3. Text blocks   headline, subtitle, labels, source and credit
4. Compose       ggplot layers on a fixed 1600 × 900 canvas
5. Export        ragg PNG at 2×
```

---

## Source

Yann LeCun, *"Evolution and Uses of CNNs and Why Deep Learning?"* ([lecture video](https://www.youtube.com/watch?v=0bMe_vCZo30)). All figures in the graphic are taken from the lecture notes.

---

## Author

Graphic by **[@RProDigest](https://x.com/RProDigest)** on X, created with the tidyverse metapackage on 13 December 2026.
