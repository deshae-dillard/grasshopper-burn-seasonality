## Overview

This repository contains data and R scripts for analyzing long-term grasshopper monitoring data from Konza Prairie Biological Station, Kansas, USA. Using approximately 30 years of monitoring data (1997–2026), this study examines temporal trends in grasshopper abundance, species richness, and community composition across watersheds managed under different burn regimes.

The study investigates how burn seasonality influences grasshopper populations and community structure, with particular emphasis on long-term population trends and differences between spring- and summer-burned watersheds.

## Research Objectives

1. Quantify long-term trends in grasshopper abundance and species richness.
2. Evaluate differences in grasshopper abundance and richness between burned and unburned treatments across watersheds with different burn seasons.
3. Examine changes in grasshopper community composition in response to fire seasonality.
4. Identify species-specific patterns of community change and evaluate the relative contributions of dominant species.

## Repository Structure

```text
grasshopper-burn-seasonality/
│
├── data/
│   ├── CGR02_0sub_002c_1996_2026.csv
|   └── CGR02_0sub_002c_1996_2026_phen.csv
|
|├── figure/
│   └── figure1.png
|
├── model/
│   ├── glmm_mod.R
│   └── rda_mod.R
│
├── README.md
├── grasshopper_fire_seasonality_analysis.R
└── grasshoppper_burn_seasonality.Rproj
```

## Data

Grasshopper abundance data were collected through long-term monitoring at Konza Prairie Biological Station. Raw datasets are available from the Konza Priarie Biological Station Data Catalogue (CGR02 Sweep sampling of Grasshoppers on Konza Prairie LTER watersheds; https://doi.org/10.6073/pasta/a7d6e4660ae286242519b788d280ccc7)

## Analyses

Analyses are conducted in R and include:

- Generalized linear mixed-effects models (GLMMs) to evaluate temporal trends in abundance and richness.
- Estimated marginal means and model predictions to quantify treatment differences.
- Community ordination and partial redundancy analysis (RDA) to evaluate changes in species composition.
- Species-level vector fitting to identify taxa associated with community patterns.
- Species abundance summaries.

## Software and Packages

Analyses were conducted in R using packages including:

- `tidyr`
- `dplyr`
- `glmmTMB`
- `emmeans`
- `vegan`
- `DHARMa`
- `performance`
- `ggplot2`
- `permute`
- `car`
- `multcomp`
- `ggrepel`

## Reproducibility

Run the analysis scripts from the project root directory. Model scripts contain supporting functions used throughout the analyses.

## Citation

If you use these data or analytical scripts, please cite the associated manuscript once published.

## Contact

For questions about the data or analyses, please contact the repository author through GitHub.
