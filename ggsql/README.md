# SQL, Meet the Grammar of Graphics

An explanatory data visualisation built in R with the `tidyverse`, in the same style as [Why go Deep](../Why%20go%20Deep). It introduces [ggsql](https://ggsql.org), Posit's grammar of graphics for SQL, and shows SQL users that every ggsql clause has a twin in ggplot2.

![SQL, meet the grammar of graphics](Plots/ggsql_grammar.png)

---

## What the graphic shows

| Panel | Meaning |
|---|---|
| **Headline** | ggsql adds grammar-of-graphics clauses to an ordinary SQL query |
| **Query ladder** | One ggsql query on the penguins data, clause by clause, beside its grammar layer and its ggplot2 twin |
| **The chart** | The scatter that query describes, drawn here in ggplot2 (bill length vs bill depth, loess smooth per species, Okabe-Ito colours) |
| **Why SQL users should care** | Claims from ggsql.org: runs in the database, no R or Python runtime, written for humans and AI, works in Positron, Quarto, Jupyter and VS Code |
| **7 clauses** | ggsql's visualisation clauses: VISUALISE, DRAW, PLACE, SCALE, FACET, PROJECT, TITLE |

---

## Folder structure

```
ggsql/
├── README.md
├── Code/
│   └── ggsql_grammar.R         # builds the graphic
├── Plots/
│   └── ggsql_grammar.png       # 3200 × 1800 px output (16:9)
└── ggsql/
    ├── penguins_query.sql      # the query on the graphic (ggsql 0.6.0 syntax)
    ├── check_query.py          # runs it in ggsql and saves ggsql's own render
    └── ggsql_actual_output.png
```

---

## Requirements

- R ≥ 4.1, ggplot2 ≥ 3.4.0
- `install.packages(c("tidyverse", "ragg", "systemfonts"))`
- On R < 4.5 also `install.packages("palmerpenguins")`. R 4.5 ships `penguins` with the same column names as ggsql's built-in `ggsql:penguins`.

**Optional fonts:** Inter and DejaVu Sans Mono, with fallback to `sans` and `mono`.

---

## Usage

Set your working directory to this folder, then run:

```r
source("Code/ggsql_grammar.R")
```

The script writes **`Plots/ggsql_grammar.png`** (1600 × 900 layout at 2×). It also saves into `Plots/` if you run it from inside `Code/`.

---

## Sources

- [ggsql.org](https://ggsql.org) and its [syntax reference](https://ggsql.org/syntax/index.html)
- Posit open source blog, [ggsql alpha release](https://opensource.posit.co/blog/2026-04-20_ggsql_alpha_release/) (20 April 2026)
- ggsql changelog: `LABEL` became `TITLE` (and `title` became `main`) in 0.6.0
