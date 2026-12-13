# Classification Is Geometry: Stretch the Space

An explanatory data visualisation built in R with the `tidyverse`. It summarises Alfredo Canziani's lecture notes *"Transformations and motivation"* and the notebook `02-space_stretching` (Atcold/pytorch-Deep-Learning): to tell classes apart, a network applies linear and non-linear transformations that move the data points until the classes become linearly separable.

![Classification is geometry: stretch the space](Plots/space_stretching.png)

---

## What the graphic shows

| Panel | Meaning |
|---|---|
| **Headline** | The lecture's core idea: an image is one point in a very high-dimensional space, and classification means transforming that space until the classes can be split by a line |
| **The same 1,000 points, four transformations** | One cloud of random points, coloured by angle so each point can be followed through every map |
| &nbsp;&nbsp;01 Original | 1,000 points drawn from `randn(n, 2)` |
| &nbsp;&nbsp;02 Linear (SVD) | `W = U Σ Vᵀ` with singular values s₁ = 1.540 and s₂ = 0.304 |
| &nbsp;&nbsp;03 Non-linear | `tanh(s · x)` with s = 5, which pushes the points to the edge of the [-1, 1] square |
| &nbsp;&nbsp;04 Random net | Linear → tanh → Linear with untrained, random weights |
| **A linear map is a matrix multiplication** | A unit square under rotation, scaling, reflection and shearing, plus translation, which is affine and not linear |
| **The five-colour spiral network** | The network drawn in the graphic: 2 inputs → 100 hidden → ReLU → 2-D embedding → 5 scores, one per spiral arm |

---

## Folder structure

```
Linear Algebra and DataViz/
├── README.md
├── Code/
│   └── space_stretching.R     # builds the graphic
└── Plots/
    └── space_stretching.png   # 3200 × 1800 px output (16:9)
```

---

## Requirements

- R ≥ 4.1 (uses the native pipe `|>` and the `\(x)` lambda syntax)
- ggplot2 ≥ 3.4.0 (for the `linewidth` argument)
- dplyr ≥ 1.1.0 and purrr ≥ 1.0.0 (for `cross_join()` and `list_rbind()`)

Install the packages:

```r
install.packages(c("tidyverse", "ragg", "systemfonts"))
```

**Optional fonts:** the script uses [Inter](https://rsms.me/inter/) and DejaVu Sans Mono when they are installed, and falls back to the system `sans` and `mono` fonts otherwise. Restart R after installing a font.

---

## Usage

Set your working directory to this folder, then run:

```r
source("Code/space_stretching.R")
```

The script writes **`Plots/space_stretching.png`**: a 1600 × 900 px layout rendered at 2× (3200 × 1800 px, 16:9) with `ragg` for crisp text. That size suits the X/Twitter timeline. It also saves into `Plots/` if you run it from inside `Code/`.

### Configuration

| Setting | Where | Effect |
|---|---|---|
| `accent`, `warn` | Palette & type | Main highlight colour, and the colour that marks translation as not linear |
| `bg`, `ink`, `ink_soft`, `ink_mute`, `rule`, `panel_bg` | Palette & type | Background, text, divider and panel colours |
| `set.seed()`, `n_points` | Section 1 | The random point cloud |
| `W_lin`, `s_tanh`, `n_hidden` | Section 1 | The linear map, the tanh scale and the random network's hidden width |
| `blocks` | Section 2 | The unit-square glyphs: one row per transformation and its matrix |
| `arch` | Section 3 | The spiral network's layers and their labels |
| `texts` | Section 4 | Every free text block: position, size, font, colour, alignment |
| `agg_png()` | Section 6 | Output size, resolution and file name |

---

## How it works

The graphic is not a conventional chart. It is a 1600 × 900 px canvas drawn entirely with ggplot2:

- **The scatter panels are real computations.** The same 1,000 points go through an SVD-built linear map, `tanh`, and an untrained two-layer network with PyTorch-style uniform initialisation.
- **Every other element is a row in a tibble.** Glyphs, architecture boxes and text blocks are data, so the layout is edited by changing values, not code.
- **Layout is computed with `dplyr`.** `mutate()` fits each point cloud into its panel, and `cross_join()` and `unnest()` turn each transformation matrix into a polygon.
- **Text is placed with `purrr::pmap()`,** which turns each row of `texts` into an `annotate("text", ...)` layer.
- **Canvas coordinates.** `scale_y_reverse()` makes y grow downward, as in a design tool, and `scale_*_identity()` uses the colours stored in the data directly.
- **Portable text rendering.** A short locale check makes the `·`, `→`, `—` and `Σ` glyphs render on Linux sessions that are not UTF-8. Windows (R ≥ 4.2) and macOS need no change.

```
Palette & type   colours, fonts (with fallbacks), px → pt helper
1. Points        the same 1,000 points under four transformations
2. Blocks        unit-square glyphs for the linear building blocks
3. Architecture  the five-colour spiral network
4. Text blocks   headline, subtitle, labels, source and credit
5. Compose       ggplot layers on a fixed 1600 × 900 canvas
6. Export        ragg PNG at 2×
```

---

## Source

Alfredo Canziani, lecture notes [*"Transformations and motivation"*](https://atcold.github.io/NYU-DLSP20/en/week01/01-3/) and the notebook [`02-space_stretching`](https://github.com/Atcold/pytorch-Deep-Learning/blob/master/02-space_stretching.ipynb) ([Atcold/pytorch-Deep-Learning](https://github.com/Atcold/pytorch-Deep-Learning)).

---

## Author

Graphic by **[@RProDigest](https://x.com/RProDigest)** on X, created with the tidyverse metapackage on 13 December 2026.
