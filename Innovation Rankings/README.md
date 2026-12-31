# South Korea, China, Japan and Singapore Climbed the Innovation Rankings While Most of Europe Slipped

An explanatory data visualisation built in R with the `tidyverse`, `ggforce` and `ggtext`, in the light style of [Toyota Diesel](../Toyota%20Diesel). It retells The Economist's *"Don't get it twisted"* bump chart of the Global Innovation Index (October 2026) as a before and after chart: each economy's rank in 2020 and in 2026, with every rank checked against WIPO's own releases. South Korea rose from 10th to 4th, China and Japan each climbed four places and Singapore three, while seven of the nine European economies shown slipped. Switzerland, Sweden and the United States held the top three.

### Before

![The Economist's bump chart "Don't get it twisted": Global Innovation Index rankings of the top 15 economies, 2020-2026](Plots/economist_original.png)

*The original: "Don't get it twisted", [The Economist](https://www.economist.com/graphic-detail/2026/10/02/the-most-innovative-countries-in-the-world), October 2026. Source: Global Innovation Index, WIPO.*

### After

![South Korea, China, Japan and Singapore climbed the innovation rankings while most of Europe slipped](Plots/innovation_rankings.png)

The full write-up is on [mubangansofu.com](https://mubangansofu.com/blog/2026-12-innovation-rankings-remake/).

---

## Why a before and after chart

The original is a bump chart: 15 tangled lines across seven years, with six of them highlighted in similar blues and reds. It shows every wiggle, but the question most readers bring, who moved up and who moved down, takes work to answer. This version keeps that one question and drops the rest. The design follows Cara Thompson's advice in her talks [Level up your plots](https://cararthompson.github.io/nhsr2022_level-up-your-plots/level-up-your-plots_nhsr.html) and [Using colour and annotations for effective story telling](https://cararthompson.github.io/wu-colour-and-annotations/colour-and-annotations_workshops-for-ukraine):

| Principle | What it does here |
|---|---|
| Use colour purposefully | Blue for the four Asian climbers, orange for the seven European economies that slipped, grey for everyone else |
| Use intuitive orientations | Better ranks sit on the right, so a climb moves right and a fall moves left |
| Reduce unnecessary eye movement | No legend: each name sits beside its own line, and "up 6" or "down 2" beside the other end |
| Add colour to text | The title's coloured words are the key, and each name takes its line's colour |
| Declutter | One pale band for the top 15, light rank guides, no y axis |
| Give everything space to breathe | One row per economy, sorted by its 2026 rank |

The trade-off is that the years in between are left out, so South Korea's dip to 10th in 2023 and Hong Kong's fall to 18th in 2024 don't show. The subtitle says so, and the full year-by-year ranks are in the table below.

---

## ggplot2 extensions used

From the [ggplot2 extensions gallery](https://exts.ggplot2.tidyverse.org/gallery/).

| Package | What it does here |
|---|---|
| [`ggforce`](https://cran.r-project.org/package=ggforce) | `geom_link2()` draws each line so that it fades in from 2020 to 2026, which shows the direction without arrowheads |
| [`ggtext`](https://cran.r-project.org/package=ggtext) | Coloured words in the title, and wrapped title, subtitle and caption boxes (`element_textbox_simple()`) |

---

## Folder structure

```
Innovation Rankings/
├── README.md
├── Code/
│   └── innovation_rankings.R   # builds the graphic
└── Plots/
    ├── economist_original.png  # the original chart, for comparison
    └── innovation_rankings.png # 3200 × 2400 px output (4:3)
```

---

## Requirements

- R ≥ 4.1 (uses the native pipe `|>`)
- ggplot2 ≥ 3.4.0 (for the `linewidth` argument)

Install the packages:

```r
install.packages(c("tidyverse", "ggforce", "ggtext", "ragg", "systemfonts"))
```

**Optional font:** the script uses [Inter](https://rsms.me/inter/) when it is installed, and falls back to the system `sans` font otherwise. Restart R after installing a font.

---

## Usage

Set your working directory to this folder, then run:

```r
dir.create("Plots", showWarnings = FALSE)
source("Code/innovation_rankings.R")
```

The script writes **`Plots/innovation_rankings.png`**: 3200 × 2400 px (4:3), rendered with `ragg`.

### Configuration

| Setting | Where | Effect |
|---|---|---|
| `d` | Data | Rank in 2020 and 2026 for each economy. Add a row to add an economy |
| `asia_climbers`, `europe_fell` | Data | Which economies take the blue and orange story colours |
| `blue`, `orange`, `grey` | Look | Story colours and the context colour |
| `title`, `subtitle`, `caption` | Look | Headline and caption text, written as `ggtext` markdown |
| `ggsave()` | End of script | Output size, resolution and file name |

---

## Source

Overall Global Innovation Index ranks as published in each edition by WIPO. The chart uses 2020 and 2026; the years in between are listed for reference. Each year was checked against that year's WIPO press release, and the 2026 release's prior-year column was checked against the 2025 ranks.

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
