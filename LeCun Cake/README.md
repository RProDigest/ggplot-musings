# Count the Bits: the Cake Is Self-supervised

An explanatory data visualisation built in R with the `tidyverse`, a sequel to [Why go Deep](../Why%20go%20Deep) in the same style. It draws Yann LeCun's cake analogy as data: how much information the machine is given per sample in reinforcement learning (the cherry), supervised learning (the icing) and self-supervised learning (the génoise).

![Count the Bits: the Cake Is Self-supervised](Plots/lecun_cake.png)

---

## What the graphic shows

| Panel | Meaning |
|---|---|
| **Headline** | Count the bits: the cake is self-supervised |
| **Bits per sample** | Three range markers on a log10 axis from 1 bit to 10 million bits: a dot at each end of the range and a thin line between, so position on the axis carries the message. Labelled with the slide's own words |
| **The cake** | Cherry, icing and génoise stacked, sized to match the analogy |
| **Millions** | A self-supervised model predicting images or video frames gets millions of bits per sample, against 10 to 10,000 for supervised learning and a few bits for some samples in RL |

The slide gives words, not exact numbers, for RL and self-supervised learning. Their range markers span the decade those words describe: 1 to 10 bits for "a few bits", and 1 to 10 million bits for "millions of bits". The supervised marker uses the slide's own 10 to 10,000.

The millions apply to images and video frames, not to text. One token from a 50,000-token vocabulary carries at most log2(50,000), about 16 bits, so text gets its volume from predicting huge numbers of tokens.

---

## Folder structure

```
LeCun Cake/
├── README.md
├── Code/
│   └── lecun_cake.R
└── Plots/
    └── lecun_cake.png   # 3200 × 1800 px output (16:9), created when you run the script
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
source("Code/lecun_cake.R")
```

The script writes **`Plots/lecun_cake.png`**: a 1600 × 900 px layout rendered at 2× (3200 × 1800 px, 16:9) with `ragg` for crisp text. That size suits the X/Twitter timeline.

### Configuration

| Setting | Where | Effect |
|---|---|---|
| `accent`, `bg`, `ink`, `ink_soft`, `ink_mute` | Palette & type | Colours, as in Why go Deep |
| `bits` | Section 1 | Paradigms, bit ranges for the range markers and the slide's wording |
| `cake` | Section 2 | Layer sizes and colours |
| `texts` | Section 3 | Every free text block |

---

## Source

Yann LeCun, talk at the Institute for Advanced Study, 16 October 2019, slide "How Much Information is the Machine Given during Learning?" ([slides](https://www.ias.edu/sites/default/files/math/special_year_workshops/lecun-20191016-ias.pdf)).

---

## Author

Graphic by **[@RProDigest](https://x.com/RProDigest)** on X, created with the tidyverse metapackage on 23 December 2026.
