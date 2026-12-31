# South Korea, China, Japan and Singapore Made the Biggest Climbs in the Innovation Rankings

An explanatory data visualisation built in R with the `tidyverse`, `ggbump` and `ggtext`, in the light style of [Toyota Diesel](../Toyota%20Diesel). It redraws The Economist's *"Don't get it twisted"* bump chart of the Global Innovation Index (October 2026) with every rank checked against WIPO's own releases. From 2020 to 2026, South Korea rose from 10th to 4th, China and Japan each climbed four places and Singapore three, while seven of the nine European economies shown slipped. Switzerland, Sweden and the United States took the top three places in every edition.

![South Korea, China, Japan and Singapore made the biggest climbs in the innovation rankings. Most of Europe slipped.](Plots/innovation_rankings.png)

---

## What changes from the original

| Original | This version |
|---|---|
| Six highlighted lines in similar blues and reds, the rest in pale grey | Colour carries one meaning for every line: blue rose, orange fell, grey held, measured from 2020 to 2026 |
| Rank shown only at 1st, 5th, 10th and 15th | Every dot shows its rank |
| Names on the right only | Names at both ends, with the net change in places on the right |
| Lines vanish below 15th, and Ireland, Israel, Canada and Hong Kong get loose labels | All 17 economies that made the top 15 in any year are followed to their real rank, down to Ireland's 23rd in 2022, with a dashed line at the top-15 cut-off |
| Headline that names no finding | Headline states the finding, and the subtitle doubles as the colour key |

---

## ggplot2 extensions used

From the [ggplot2 extensions gallery](https://exts.ggplot2.tidyverse.org/gallery/).

| Package | What it does here |
|---|---|
| [`ggbump`](https://cran.r-project.org/package=ggbump) | Smooth sigmoid lines between each year's ranks (`geom_bump()`) |
| [`ggtext`](https://cran.r-project.org/package=ggtext) | Coloured words in the title and subtitle, wrapped text boxes, and the coloured change after each name (`element_textbox_simple()`, `geom_richtext()`) |

---

## Folder structure

```
Innovation Rankings/
├── README.md
├── Code/
│   └── innovation_rankings.R   # builds the graphic
└── Plots/
    └── innovation_rankings.png # 3200 × 2400 px output (4:3)
```

---

## Requirements

- R ≥ 4.1 (uses the native pipe `|>` and the `\(x)` lambda syntax)
- ggplot2 ≥ 3.4.0 (for the `linewidth` argument)

Install the packages:

```r
install.packages(c("tidyverse", "ggbump", "ggtext", "ragg", "systemfonts"))
```

**Optional font:** the script uses [Inter](https://rsms.me/inter/) when it is installed, and falls back to the system `sans` font otherwise. Restart R after installing a font.

---

## Usage

Set your working directory to this folder, then run:

```r
dir.create("Plots", showWarnings = FALSE)
source("Code/innovation_rankings.R")
```

The script writes **`Plots/innovation_rankings.png`**: 3200 × 2400 px (4:3), rendered with `ragg`. The chart is taller than 16:9 so that 23 ranks stay readable.

### Configuration

| Setting | Where | Effect |
|---|---|---|
| `ranks` | Data | One row per economy, one column per GII edition. Add a row to add an economy |
| `blue`, `orange`, `held` | Look | Colours for rose, fell and held |
| `title`, `subtitle`, `caption` | Look | Headline and caption text, written as `ggtext` markdown |
| `ggsave()` | End of script | Output size, resolution and file name |

---

## Source

Overall Global Innovation Index ranks as published in each edition by WIPO. Each year was checked against that year's WIPO press release, and the 2026 release's prior-year column was checked against the 2025 ranks.

- 2020: [WIPO press release, GII 2020](https://www.wipo.int/pressroom/en/articles/2020/article_0017.html)
- 2021: [WIPO press release, GII 2021](https://www.wipo.int/pressroom/en/articles/2021/article_0008.html)
- 2022: [WIPO press release, GII 2022](https://www.wipo.int/pressroom/en/articles/2022/article_0011.html)
- 2023: [WIPO press release, GII 2023](https://www.wipo.int/pressroom/en/articles/2023/article_0011.html)
- 2024: [WIPO press release, GII 2024](https://www.wipo.int/pressroom/en/articles/2024/article_0013.html)
- 2025: [GII 2025 results](https://www.wipo.int/web-publications/global-innovation-index-2025/en/gii-2025-results.html)
- 2026: [WIPO press release, GII 2026](https://www.wipo.int/pressroom/en/articles/2026/article_0014.html)
- Ireland 2022 (23rd) and 2023 (22nd), outside the published top 20: WIPO's GII country profiles for Ireland, [2023](https://www.wipo.int/edocs/gii-ranking/2023/ie.pdf) and [2026](https://www.wipo.int/edocs/gii-ranking/2026/ie.pdf)

| Economy | 2020 | 2021 | 2022 | 2023 | 2024 | 2025 | 2026 |
|---|---|---|---|---|---|---|---|
| Switzerland | 1 | 1 | 1 | 1 | 1 | 1 | 1 |
| Sweden | 2 | 2 | 3 | 2 | 2 | 2 | 2 |
| United States | 3 | 3 | 2 | 3 | 3 | 3 | 3 |
| United Kingdom | 4 | 4 | 4 | 4 | 5 | 6 | 6 |
| Netherlands | 5 | 6 | 5 | 7 | 8 | 8 | 7 |
| Denmark | 6 | 9 | 10 | 9 | 10 | 9 | 9 |
| Finland | 7 | 7 | 9 | 6 | 7 | 7 | 8 |
| Singapore | 8 | 8 | 7 | 5 | 4 | 5 | 5 |
| Germany | 9 | 10 | 8 | 8 | 9 | 11 | 11 |
| South Korea | 10 | 5 | 6 | 10 | 6 | 4 | 4 |
| Hong Kong | 11 | 14 | 14 | 17 | 18 | 15 | 14 |
| France | 12 | 11 | 12 | 11 | 12 | 13 | 13 |
| Israel | 13 | 15 | 16 | 14 | 15 | 14 | 15 |
| China | 14 | 12 | 11 | 12 | 11 | 10 | 10 |
| Ireland | 15 | 19 | 23 | 22 | 19 | 18 | 19 |
| Japan | 16 | 13 | 13 | 13 | 13 | 12 | 12 |
| Canada | 17 | 16 | 15 | 15 | 14 | 17 | 16 |

WIPO notes that changes in its method and in the underlying data affect comparisons from one edition to the next, so a move of one or two places is a weak signal.

The original chart: The Economist, *"Don't get it twisted"*, in [Graphic detail](https://www.economist.com/graphic-detail/2026/10/02/the-most-innovative-countries-in-the-world), 2 October 2026.

---

## Author

Graphic by **[@RProDigest](https://x.com/RProDigest)** on X, created with the tidyverse metapackage on 31 December 2026.
