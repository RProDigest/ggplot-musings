# Even a Perfect Receiver Needs 22 dB for 5G's Top CQI

An explanatory data visualisation built in R with the `tidyverse`, in the light style of [Toyota Diesel](../Toyota%20Diesel). It draws the 15 entries of 5G NR's 4-bit CQI table 2 (up to 256QAM) as a staircase under Shannon's limit, C/B = log₂(1 + SNR). Each step starts at the lowest SNR at which Shannon allows that spectral efficiency, so the chart shows how much signal quality each CQI needs even before any real-world loss.

---

## ggplot2 extensions used

From the [ggplot2 extensions gallery](https://exts.ggplot2.tidyverse.org/gallery/), in the spirit of Cédric Scherer's talks on ggplot2 extensions.

| Package | What it does here |
|---|---|
| [`geomtextpath`](https://cran.r-project.org/package=geomtextpath) | Writes "Shannon limit" along the curve itself (`geom_textline()`) |
| [`ggforce`](https://cran.r-project.org/package=ggforce) | Marks CQI 1 and CQI 15 with labelled call-outs (`geom_mark_circle()`) |
| [`ggtext`](https://cran.r-project.org/package=ggtext) | Colours the modulation names in the subtitle and formats the caption |

---

## What the graphic shows

| Panel | Meaning |
|---|---|
| **Headline** | CQI 15 (256QAM, 7.41 bits/s/Hz) needs at least 22.3 dB even at the Shannon limit; the number is computed in the script |
| **Curve** | Shannon's limit, log₂(1 + SNR), from −12 dB to 30 dB |
| **Staircase** | Each CQI's spectral efficiency, starting at its Shannon minimum SNR, 10·log₁₀(2^η − 1), and coloured by modulation |
| **Call-outs** | CQI 1 (QPSK, 0.15 bits/s/Hz) works from −9.5 dB; CQI 15 needs 22.3 dB |

Spectral efficiency is computed as Qm × (code rate × 1024) / 1024 from the table's code rates, so the plot carries no typed-in efficiencies.

---

## Check before posting

CQI 2 to 15 were checked against the efficiencies printed in TS 38.521-4, Table A.4-2. CQI 1 (QPSK, code rate 78) is taken from TS 38.214 and was not cross-checked online; it is worth a glance at the spec.

---

## Folder structure

```
Shannon and CQI/
├── README.md
├── Code/
│   └── shannon_cqi.R
└── Plots/
    └── shannon_cqi.png   # 3200 × 1800 px output (16:9), created when you run the script
```

---

## Requirements

- R ≥ 4.1 (uses the native pipe `|>` and the `\(x)` lambda syntax)
- ggplot2 ≥ 3.5.0

Install the packages:

```r
install.packages(c("tidyverse", "ggtext", "geomtextpath", "ggforce", "ragg", "systemfonts"))
```

**Optional fonts:** the script uses [Inter](https://rsms.me/inter/) when installed, and falls back to the system fonts otherwise. Restart R after installing a font.

---

## Usage

Set your working directory to this folder, then run:

```r
dir.create("Plots", showWarnings = FALSE)
source("Code/shannon_cqi.R")
```

The script writes **`Plots/shannon_cqi.png`**: 3200 × 1800 px (16:9), saved with `ragg`. That size suits the X/Twitter timeline. The image isn't in the repo yet; it's added once the script has been run.

---

## Source

3GPP TS 38.214, *NR; Physical layer procedures for data*, Table 5.2.2.1-3 (4-bit CQI table 2). Shannon, C. E. (1948), *A Mathematical Theory of Communication*.

---

## Draft post for X

```
Even a perfect receiver needs 22 dB of SNR for 5G's top CQI.

I put NR's 4-bit CQI table 2 under Shannon's limit, log2(1+SNR). Each step starts at the lowest SNR Shannon allows. Real links sit further right.

Built in #rstats with #ggplot2, geomtextpath and ggforce.
```

---

## Author

Graphic by **[@RProDigest](https://x.com/RProDigest)** on X, created with the tidyverse metapackage on 26 December 2026.
