# The Four Pillars of Data Governance

An outline temple drawn in R with `ggplot2`. The roof is data governance, and four pillars hold it up: Purpose; Principles; People and Processes; and Policies, Practices and Technologies.

![Outline of a temple with Data Governance in the roof and four pillars: Purpose; Principles; People and Processes; Policies, Practices and Technologies](Plots/data_governance.png)

---

## What the graphic shows

| Pillar | What it asks for |
|---|---|
| **Purpose** | Define what the data should help achieve |
| **Principles** | Protect privacy, act fairly, stay accountable |
| **People and Processes** | Assign responsibility for every step |
| **Policies, Practices and Technologies** | Set access, storage and retention rules |

---

## Folder structure

```
Data Governance/
├── README.md
├── Code/
│   └── data_governance.R     # draws the temple
└── Plots/
    └── data_governance.png   # 2520 × 1890 px output (4:3)
```

---

## Requirements

- R with ggplot2 ≥ 3.4.0 (for the `linewidth` aesthetic)
- ragg and systemfonts

Install the packages:

```r
install.packages(c("ggplot2", "ragg", "systemfonts"))
```

**Recommended font:** [Inter](https://rsms.me/inter/). The script uses Inter when it is installed and Arial otherwise. Restart R after installing a font.

---

## Usage

Set your working directory to this folder, then run:

```r
source("Code/data_governance.R")
```

The script writes **`Plots/data_governance.png`**: 2520 × 1890 px (4:3), rendered with `ragg` for crisp text. It also saves into `Plots/` if you run it from inside `Code/`.

### Configuration

| Setting | Where | Effect |
|---|---|---|
| `navy`, `grey`, `white` | Style | Background, beam and base, roof and text colours |
| `pillars` | Content | Name, description, colour and position of each pillar |
| `stroke` | Helpers | Outline thickness |
| `xlim`, `ylim` | Helpers | Visible area of the canvas |
| `ggsave()` | End of script | Output size, resolution and file name |

---

## How it works

- **Coordinates from the original.** One plot unit is one pixel of the original chart, so the positions in the code can be checked against it directly.
- **Sharp corners.** Every box is a polygon with `linejoin = "mitre"`, because `ragg` rounds the corners of thick `geom_rect()` outlines.
- **Layering.** The shafts are drawn first, and the boxes above and below cover their ends.
- **Text that scales.** Text sizes are set in canvas units and converted to millimetres, so they stay in proportion to the shapes.

---

## Source

- **Visual:** redrawn from a graphic in *AI and Digital Transformation in Government*, an online course by UNESCO and Saïd Business School, University of Oxford. The layout and colours follow the course graphic; the short pillar descriptions were added for this version.
- **Framework:** UNESCO et al., [*Data Governance Toolkit: Navigating Data in the Digital Age*](https://unesdoc.unesco.org/ark:/48223/pf0000394518) (2025).

Rights in the original course graphic remain with its owners.

---

## Author

Graphic by **[@RProDigest](https://x.com/RProDigest)** on X, created with `ggplot2` on 29 December 2026.
