# Adaptive Edge-to-Cloud Computation Offloading for Computer Vision (SLR)

Reproducible bibliometric and systematic literature review pipeline (2020–2024) based on **Scopus** and **Web of Science** records (**31 core studies**, **913 cited references**), implemented in **R** (`bibliometrix`, `dplyr`, `tidyr`, `ggplot2`) and documented with **Quarto**.

![Graphical Abstract](figs/graphical_abstract.png)

## Repository Structure

* `scripts/` — Reproducible R scripts (`00_setup_env.R`, `01_data_and_overview.R`, `02_sources_and_synthesis.R`, `03_prisma_flow.R`).
* `outputs/` — Exported summary tables (`.csv`) and intermediate R objects (`.rds`).
* `figs/` — Generated plots and reference maps (PRISMA flow, Bradford's Law, Thematic Map, MCA, affiliations, network/world maps).
* `*.qmd` & `_quarto.yml` — Quarto website source files (rendered output in `docs/` for GitHub Pages).

## How to Run

Run the scripts in order from the repository root:

```r
source("scripts/00_setup_env.R")
source("scripts/01_data_and_overview.R")
source("scripts/02_sources_and_synthesis.R")
source("scripts/03_prisma_flow.R")