# Training Compute Doubles Every N Months

An explanatory data visualisation built in R with the `tidyverse`, in the same dark style as [Why go Deep](../Why%20go%20Deep) and a follow-on to [Compute](../Compute). Every dot is a notable AI model in Epoch AI's open data since 2010, on a log scale of training compute. A straight line fitted to log10(FLOP) against date gives the growth per year and the doubling time, and those numbers go straight into the headline.

![Training Compute Doubles Every N Months](Plots/training_compute.png)

---

## What the graphic shows

| Panel | Meaning |
|---|---|
| **Headline** | Training compute doubles every N months, with N computed from the fit |
| **Scatter** | Training compute (FLOP, log scale) against publication date for notable models since 2010, with the fitted trend and labelled milestones (AlexNet, ResNet-152, Transformer, GPT-3, GPT-4, Gemini 1.0 Ultra) |
| **Models** | How many notable models with a compute estimate went into the fit |
| **Per year** | Growth factor per year from the fit |
| **Doubling time** | Months to double on the fitted trend |

The script reads the live dataset, so the numbers change when Epoch AI updates it. The download date goes in the caption, and the fit is printed to the console. A milestone is skipped if its name is not in the data.

---

## Folder structure

```
Training Compute/
├── README.md
├── Code/
│   └── training_compute.R
└── Plots/
    └── training_compute.png   # 3200 × 1800 px output (16:9), created when you run the script
```

---

## Requirements

- R ≥ 4.1 (uses the native pipe `|>` and the `\(x)` lambda syntax)
- ggplot2 ≥ 3.4.0

Install the packages:

```r
install.packages(c("tidyverse", "ragg", "systemfonts", "scales"))
```

**Optional fonts:** the script uses [Inter](https://rsms.me/inter/) and DejaVu Sans Mono when they are installed, and falls back to the system `sans` and `mono` fonts otherwise. Restart R after installing a font.

---

## Usage

Set your working directory to this folder, then run:

```r
dir.create("Plots", showWarnings = FALSE)
source("Code/training_compute.R")
```

The script writes **`Plots/training_compute.png`**: a 1600 × 900 px layout rendered at 2× (3200 × 1800 px, 16:9) with `ragg` for crisp text. That size suits the X/Twitter timeline.

### Configuration

| Setting | Where | Effect |
|---|---|---|
| `epoch_url` | Section 0 | The dataset. Save a copy and point this at it to freeze the numbers |
| `date >= as.Date("2010-01-01")` | Section 0 | Start of the fit |
| `milestones` | Section 2 | Model names (regular expressions) and labels to mark |
| `texts` | Section 4 | Every free text block |

---

## Source

Epoch AI, "Data on AI Models" (CC BY), [documentation](https://epoch.ai/data/notable-ai-models-documentation). CSV, updated daily: https://epoch.ai/data/all_ai_models.csv. Notable models are the rows with an entry in "Notability criteria".

---

## Author

Graphic by **[@RProDigest](https://x.com/RProDigest)** on X, created with the tidyverse metapackage on 23 December 2026.
