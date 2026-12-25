# In Chess, the Game Ends When the King Falls

A quote poster rebuilt from a photograph, drawn entirely in R with `ggplot2` and the `tidyverse`. The wooden board, the chess pieces, the crumpled note, its shadow and the lighting are all geoms. No image file is read at any point.

> **The image is made by the script.** Run `Code/chess_quote.R` to create `Plots/chess_quote.png`.

---

## What the graphic shows

| Element | How it is drawn |
|---|---|
| **The quote** | "In chess / the game ends when / the king falls / not when / a pawn takes / your queen", in heavy condensed capitals that follow the tilt and perspective of the note |
| **Chessboard** | Squares on a flat plane, projected so they shrink and converge as they recede |
| &nbsp;&nbsp;Wood | Wavy grain lines and short fibres in each square, with the grain direction set per square |
| **Black pawn** | A stack of shaded ellipses, one for each horizontal slice of a turned piece, with a sphere for the head |
| **Cream pieces** | The bases of two pieces at the far edge, cut off by the frame as in the photograph |
| **Crumpled note** | A four-cornered sheet with ragged edges, soft folds, 1,600 tiny crinkles and worn print |
| **Light** | Soft cast and contact shadows, a drop shadow under the note, a warm pool of light and a vignette |

---

## Folder structure

```
Chess Quote/
├── README.md
├── Code/
│   └── chess_quote.R     # draws the poster
└── Plots/
    └── chess_quote.png   # 2000 × 2400 px output (5:6), created by the script
```

---

## Requirements

- R ≥ 4.1 (uses the native pipe `|>` and `\(x)` functions)
- ggplot2 ≥ 3.4.0 (for the `linewidth` aesthetic)
- dplyr ≥ 1.1.0 (for `reframe()`) and purrr ≥ 1.0.0 (for `list_rbind()`), both part of tidyverse 2.0

Install the packages:

```r
install.packages(c("tidyverse", "ragg", "systemfonts"))
```

**Recommended font:** [Roboto Condensed](https://fonts.google.com/specimen/Roboto+Condensed) is the closest open match to the lettering on the note. The script picks the first font it finds from Roboto Condensed, Archivo Narrow, Arial Narrow, Liberation Sans Narrow, Helvetica Neue, Arial, Inter and Liberation Sans, then falls back to `sans`. It prints the font it used. Restart R after installing a font.

---

## Usage

Set your working directory to this folder, then run:

```r
source("Code/chess_quote.R")
```

The script writes **`Plots/chess_quote.png`**: 2000 × 2400 px (5:6), rendered with `ragg` for crisp text. It also saves into `Plots/` if you run it from inside `Code/`, and creates the folder on the first run.

### Configuration

| Setting | Where | Effect |
|---|---|---|
| `paper`, `ink`, `black_tones`, `cream_tones` | Canvas and palette | Note, text and piece colours |
| `board` | Section 1 | Camera: where the files converge, square size and depth |
| `pawn_profile`, `base_profile` | Section 2 | Shape of the turned pieces, as height against radius |
| `pawn` | Section 2 | Position and size of the black pawn |
| `note_tl`, `note_tr`, `note_br`, `note_bl` | Section 3 | Corners of the note |
| `n_crinkles` | Section 3 | How crumpled the paper looks |
| `quote`, `s_left` | Section 4 | The words, their line positions and the left margin |
| `ggsave()` | End of script | Output size, resolution and file name |

---

## How it works

- **A projected board.** Each square is defined on a flat plane and mapped to the canvas with a perspective projection. The projection keeps straight lines straight, so four corners draw each square and one segment draws each joint.
- **Texture from geoms.** Wood grain is `geom_path()`, fibres are `geom_segment()`, and the paper's unevenness is a `geom_raster()` of computed light and shade, built from sums of sine waves rather than a picture.
- **Turned pieces from ellipses.** `lathe()` slices a piece's profile into 180 ellipses and draws them from the base up. Each slice is shaded by the slope of the profile, so ledges catch the light and overhangs fall into shade; two inner ellipses shifted left give the rounded highlight.
- **Text on the paper.** `note_x()` and `note_y()` map positions on the sheet to the canvas. Each line takes the sheet's angle and width there, and `systemfonts::string_width()` sizes the longest line to fill the note.
- **Soft shadows.** Stacks of faint ellipses and enlarged, offset copies of the note's outline build up soft-edged shadows.
- **Identity scales.** Every colour, alpha, size and line width is computed in the data and passed through `scale_*_identity()`.
- **Repeatable.** `set.seed(2027)` and fixed noise seeds give the same poster on every run.

---

## Source

Recreated from a photograph of the quote on a crumpled note lying on a chessboard. No external data.

---

## Author

Graphic by **[@RProDigest](https://x.com/RProDigest)** on X, created with `ggplot2` and the `tidyverse` on 25 December 2026.
