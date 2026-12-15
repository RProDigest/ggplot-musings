# Attention Is a Soft Lookup: Ask Every Key

An explanatory data visualisation built in R with the `tidyverse`. It summarises Alfredo Canziani's NYU Deep Learning (Spring 2020) lecture notes, Week 12.3 *"Attention and the Transformer"*: transformers are built from attention modules that map sets, not sequences, and each hidden state is a mix of values weighted by how well a query matches every key.

![Attention is a soft lookup: ask every key](Plots/attention_transformer.png)

---

## What the graphic shows

| Panel | Meaning |
|---|---|
| **Headline** | Attention as a key-value lookup: a query is compared with every key, and the values are mixed by those scores |
| **Attention matrix A** | Three 8 × 8 maps, keys as rows and queries as columns, so each query's weights aᵢ form one column and H = V A holds as in the notes; computed in R from the formulas in the notes |
| &nbsp;&nbsp;Hard · argmax | One-hot columns: each query picks exactly one key (‖a‖₀ = 1) |
| &nbsp;&nbsp;Soft · head 1 | Softargmax with β = 1/√d: each column spreads its weight and sums to 1 (‖a‖₁ = 1) |
| &nbsp;&nbsp;Soft · head 2 | Its own W_q and W_k, so the same inputs give a different pattern |
| **Formulas** | a = [soft](arg)max_β(Kᵀq), h = V a, H = V A, β = 1/√d |
| **The encoder module** | x₁ … xₜ → Self-attention → Add, Norm → 1D-conv → Add, Norm → h (Enc), with the two residual bypasses. The decoder adds cross-attention: query from the target yᵢ, keys and values from h (Enc) |
| **Positional encoding** | E(p, 2i) = sin(p / 10000^(2i/d)) and E(p, 2i+1) = cos(…), for 64 positions × 32 dimensions. Amber is −1, teal is +1 |

---

## Folder structure

```
Attention and the Transformer/
├── README.md
├── Code/
│   └── attention_transformer.R    # builds the graphic
└── Plots/
    └── attention_transformer.png  # 3200 × 1800 px output (16:9)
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
source("Code/attention_transformer.R")
```

The script writes **`Plots/attention_transformer.png`**: a 1600 × 900 px layout rendered at 2× (3200 × 1800 px, 16:9) with `ragg` for crisp text. That size suits the X/Twitter timeline. It also saves into `Plots/` if you run it from inside `Code/`.

### Configuration

| Setting | Where | Effect |
|---|---|---|
| `accent`, `warm` | Palette & type | Highlight colour, and the colour for negative values in the positional encoding |
| `bg`, `ink`, `ink_soft`, `ink_mute` | Palette & type | Background and text colours |
| `set.seed()`, `t_len`, `d` | Section 1 | The random inputs, the number of tokens (8) and their dimension (16) |
| `attention()` | Section 1 | Hard (argmax) or soft (softargmax, β = 1/√d) attention for one head |
| `enc` | Section 2 | The encoder boxes and their labels |
| `pe_d`, `pe_p` | Section 3 | Dimensions and positions in the positional-encoding map |
| `texts` | Section 4 | Every free text block: position, size, font, colour, alignment |
| `agg_png()` | Section 6 | Output size, resolution and file name |

---

## How it works

The graphic is a 1600 × 900 px canvas drawn entirely with ggplot2, and its heatmaps are real computations, not drawings:

- **Attention maps:** random inputs X ∈ ℝ^(16×8) and random W_q, W_k give queries and keys; each query's scores Kᵀq go through argmax (hard) or softargmax with β = 1/√d (soft). Two sets of weights give two heads. `map()` and `list_rbind()` build one tidy row per query-key pair.
- **Positional encoding:** `expand_grid()` makes every position-dimension pair, and `mutate()` applies the sin/cos formula from the notes.
- **Every element is a row in a tibble.** Tiles, boxes, arrows and text blocks are data, so the layout is edited by changing values, not code. Text is placed with `purrr::pmap()`.
- **Canvas coordinates.** `scale_y_reverse()` makes y grow downward, as in a design tool, and `scale_*_identity()` uses the colours stored in the data directly.
- **Portable text rendering.** A short locale check makes glyphs such as `β`, `√`, `ᵀ` and `→` render on Linux sessions that are not UTF-8. Windows (R ≥ 4.2) and macOS need no change.

```
Palette & type   colours, fonts (with fallbacks), px → pt helper
1. Attention     hard and soft attention maps for two heads
2. Encoder       boxes, arrows and residual bypasses
3. Positional    sin/cos encoding, 64 positions × 32 dims
4. Text blocks   headline, subtitle, labels, formulas, source and credit
5. Compose       ggplot layers on a fixed 1600 × 900 canvas
6. Export        ragg PNG at 2×
```

---

## Source

Alfredo Canziani, NYU Deep Learning (Spring 2020), Week 12.3 *"Attention and the Transformer"* ([lecture notes](https://atcold.github.io/NYU-DLSP20/en/week12/12-3/), [lecture video](https://www.youtube.com/watch?v=f01J0Dri-6k)). The formulas in the graphic are taken from the lecture notes.

---

## Author

Graphic by **[@RProDigest](https://x.com/RProDigest)** on X, created with the tidyverse metapackage on 15 December 2026.
