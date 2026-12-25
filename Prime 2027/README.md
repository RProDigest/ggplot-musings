# 2027 Ends a 1,848-Year Wait

An explanatory data visualisation built in R with `dplyr` and `ggplot2`. It tests every year from 1 to 2027 against three prime definitions. Only five years pass all three, and 2027 is the first since 179.

![2027 ends a 1,848-year wait](Plots/Prime2027.png)

---

## What the graphic shows

| Panel | Meaning |
|---|---|
| **Headline** | 2027 is the first year in 1,848 years to pass all three prime tests |
| **Timeline** | Every prime year from 1 to 2027. Grey ticks are prime years; orange lines are the five that pass all three tests: 5, 11, 59, 179 and 2027 |
| **Bracket** | The gap from 179 to 2027 |
| **Why 2027 qualifies** | The three tests, worked through for 2027 |
| &nbsp;&nbsp;Safe prime | 2027 = 2 × 1013 + 1, and 1013 is prime |
| &nbsp;&nbsp;Super-prime | 2027 is the 307th prime, and 307 is prime |
| &nbsp;&nbsp;Lower twin prime | 2027 and 2029 are both prime |

---

## Folder structure

```
Prime 2027/
├── README.md
├── Code/
│   └── Prime2027.R      # finds the years and builds the graphic
└── Plots/
    └── Prime2027.png    # 2400 × 1920 px output (5:4)
```

---

## Requirements

- R ≥ 4.1 (uses the native pipe `|>`)
- ggplot2 ≥ 3.4.0 (for the `linewidth` argument)

Install the packages:

```r
install.packages(c("dplyr", "ggplot2", "ragg", "systemfonts"))
```

**Optional font:** the script uses [Inter](https://rsms.me/inter/) when it is installed, and falls back to the system `sans` font otherwise. Restart R after installing a font.

---

## Usage

Set your working directory to this folder, then run:

```r
source("Code/Prime2027.R")
```

The script prints the five qualifying years and writes **`Plots/Prime2027.png`**: 2400 × 1920 px (5:4), rendered with `ragg` for crisp text. It also saves into `Plots/` if you run it from inside `Code/`.

### Configuration

| Setting | Where | Effect |
|---|---|---|
| `ink`, `teal`, `orange`, `paper`, `muted` | Palette | Text, heading, highlight, background and secondary text colours |
| `font` | Palette | Typeface, with its fallback |
| `axis_years` | Layout | Years labelled on the time scale |
| `txt()`, `line()` | Layout | Helpers that place each text block and line: position, size, colour |
| `ggsave()` | End of script | Output size, resolution and file name |

---

## How it works

- **Primes by trial division.** `is_prime()` tests each number up to 2029, two years past the end, so that 2027's twin can be checked.
- **Three tests as columns.** `mutate()` adds `safe`, `super` and `lower_twin` to a tibble of prime years; `filter()` keeps the years that pass all three, and `lag()` gives the gap between them.
- **A built-in check.** `stopifnot()` halts the script if the five years, the 1,848-year gap or 2027's position as the 307th prime ever change.
- **A fixed canvas.** The graphic is drawn on a 100 × 80 grid with `theme_void()`; `pos()` converts a year to its horizontal position.
- **Portable text rendering.** A short locale check makes the `×` glyph render on Linux sessions that are not UTF-8.

---

## Source

No external data: every value is computed in the script.

---

## Author

Graphic by **[@RProDigest](https://x.com/RProDigest)** on X, created with `dplyr` and `ggplot2` on 25 December 2026.
