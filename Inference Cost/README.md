# GPT-3.5-level AI Got 286 Times Cheaper in 23 Months

An explanatory data visualisation built in R with the `tidyverse`, in the light style of [Toyota Diesel](../Toyota%20Diesel) and a companion to [Training Compute](../Training%20Compute): the compute used to train frontier models keeps rising, while the price of using a model of fixed quality keeps falling. It plots the AI Index's two price points on a log scale, with an inset of what one dollar buys.

---

## ggplot2 extensions used

From the [ggplot2 extensions gallery](https://exts.ggplot2.tidyverse.org/gallery/), in the spirit of Cédric Scherer's talks on ggplot2 extensions.

| Package | What it does here |
|---|---|
| [`geomtextpath`](https://cran.r-project.org/package=geomtextpath) | Writes "286× cheaper" along the price drop (`geom_textsegment()`) |
| [`ggrepel`](https://cran.r-project.org/package=ggrepel) | Places the two end-point labels (`geom_text_repel()`) |
| [`patchwork`](https://cran.r-project.org/package=patchwork) | Adds the "What $1 buys" panel inside the main plot (`inset_element()`) |
| [`ggtext`](https://cran.r-project.org/package=ggtext) | Markdown title and caption |

---

## What the graphic shows

| Panel | Meaning |
|---|---|
| **Headline** | $20 / $0.07 = 286 times cheaper, over the 23 months from November 2022 to October 2024 (both computed in the script) |
| **Main plot** | Price per million tokens for the cheapest model scoring at least GPT-3.5's 64.8% on MMLU: $20 in November 2022, $0.07 in October 2024 (Gemini-1.5-Flash-8B), on a log scale |
| **What $1 buys** | 50,000 tokens in November 2022 against about 14.3 million in October 2024 |
| **Subtitle** | Across tasks, the AI Index finds LLM prices falling anywhere from 9 to 900 times a year |

---

## Check before posting

The AI Index text calls this "a more than 280-fold reduction in approximately 18 months", but November 2022 to October 2024 is 23 months. The headline uses the 23 months computed from the two dates; change it if you'd rather quote the report's wording.

---

## Folder structure

```
Inference Cost/
├── README.md
├── Code/
│   └── inference_cost.R
└── Plots/
    └── inference_cost.png   # 3200 × 1800 px output (16:9), created when you run the script
```

---

## Requirements

- R ≥ 4.1 (uses the native pipe `|>` and the `\(x)` lambda syntax)
- ggplot2 ≥ 3.5.0

Install the packages:

```r
install.packages(c("tidyverse", "ggtext", "geomtextpath", "ggrepel", "patchwork", "ragg", "systemfonts"))
```

**Optional fonts:** the script uses [Inter](https://rsms.me/inter/) when installed, and falls back to the system fonts otherwise. Restart R after installing a font.

---

## Usage

Set your working directory to this folder, then run:

```r
dir.create("Plots", showWarnings = FALSE)
source("Code/inference_cost.R")
```

The script writes **`Plots/inference_cost.png`**: 3200 × 1800 px (16:9), saved with `ragg`. That size suits the X/Twitter timeline. The image isn't in the repo yet; it's added once the script has been run.

---

## Source

Stanford HAI, [*AI Index 2025: State of AI in 10 Charts*](https://hai.stanford.edu/news/ai-index-2025-state-of-ai-in-10-charts), "Models Become Cheaper to Use".

---

## Draft post for X

```
In November 2022, a model as good as GPT-3.5 on MMLU cost $20 per million tokens. By October 2024 it cost $0.07.

That's 286 times cheaper. A dollar went from 50,000 tokens to about 14 million (Stanford AI Index 2025).

Built in #rstats with #ggplot2, geomtextpath and ggrepel.
```

---

## Author

Graphic by **[@RProDigest](https://x.com/RProDigest)** on X, created with the tidyverse metapackage on 26 December 2026.
