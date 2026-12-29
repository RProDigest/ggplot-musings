# Ants Never Quit

A poster drawn entirely in R with `ggplot2` and the `tidyverse`. One line of ants meets three obstacles in a slice through the ground, and finds a way past each of them. No image file is read at any point.

![Ants never quit: a line of ants climbs a wall, swims a pool and digs under a boulder](Plots/ants_never_quit.png)

---

## What the graphic shows

| Obstacle | What the ants do |
|---|---|
| **Block the path** | They climb over the wall |
| **Flood it** | They swim across the pool |
| **Bury it** | They dig under the boulder |

A red line traces the whole route, and the red ant at the far right is the one that made it through.

---

## Folder structure

```
Ants Never Quit/
├── README.md
├── Code/
│   └── ants_never_quit.R     # draws the poster
└── Plots/
    └── ants_never_quit.png   # 2160 × 2700 px output (4:5)
```

---

## Requirements

- R ≥ 4.1 (uses the native pipe `|>`)
- ggplot2 ≥ 3.4.0 (for the `linewidth` aesthetic)
- tidyverse, ragg and systemfonts

Install the packages:

```r
install.packages(c("tidyverse", "ragg", "systemfonts"))
```

**Recommended font:** [Inter](https://rsms.me/inter/). The script uses Inter when it is installed and Arial otherwise. Restart R after installing a font.

---

## Usage

Set your working directory to this folder, then run:

```r
source("Code/ants_never_quit.R")
```

The script writes **`Plots/ants_never_quit.png`**: 2160 × 2700 px (4:5), rendered with `ragg` for crisp text. It also saves into `Plots/` if you run it from inside `Code/`, and creates the folder on the first run.

### Configuration

| Setting | Where | Effect |
|---|---|---|
| `sky`, `ink`, `ant`, `soils`, `accent` | Style | Main colours of the poster |
| `g`, `wall`, `pool`, `dig` | The trail | Ground level, and where each obstacle starts and ends |
| `wave()`, `burrow()` | The trail | Shape of the water surface and the tunnel |
| `body`, `limbs()` | One ant | Shape of the ant and its legs |
| `ants` | The colony | Where each ant stands, as a distance along the trail |
| `labels` | Scenery | The words above each obstacle |
| `ggsave()` | End of script | Output size, resolution and file name |

---

## How it works

- **One trail.** The wall, pool and tunnel are all part of a single path. Each ant is placed by its distance along it, using `approx()`, and the red line is the same path drawn with `geom_path()`.
- **One ant, 16 copies.** The body is a set of ovals and the legs are smooth curves with three different strides. `crossing()` and `unnest()` copy it to every position, and a rotation turns each copy to follow the slope.
- **Swimming.** The water is drawn again, half see-through, in front of the ants, so their legs sit below the surface.
- **The boulder.** Twelve triangles share eleven corner points, each filled with a lighter or darker shade.
- **The tunnel.** The path is shifted sideways by a fixed distance and drawn as one thick line in the sky colour.
- **Repeatable.** `set.seed(7)` gives the same grit and brick colours on every run.

---

## Source

Inspired by a poster shared online, creator unknown. No external data.

---

## Author

Graphic by **[@RProDigest](https://x.com/RProDigest)** on X, created with `ggplot2` and the `tidyverse` on 29 December 2026.
