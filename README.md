# Student Performance Analytics

Descriptive statistical analysis of the Portuguese-language student performance dataset using R. This practical group assignment was prepared for Master 1 MIAGE, University of Douala, academic year 2026–2027.

## Dataset

The original `student-por.csv` contains 649 observations and 33 variables, exceeding the assignment requirements of 300 rows and 22 columns. It uses semicolon-separated fields. Source: [UCI Student Performance dataset](https://doi.org/10.24432/C5TG7T), Paulo Cortez.

## Project contents

- `scripts/TPE_Statistique.R`: original student script, modules 00–16, unchanged.
- `data/raw/`: source CSV.
- `data/processed/`: exported statistics, matrices, analytical dataset, and final key indicators.
- `figures/`: original histogram and eight additional graphical exports.
- `screenshots/`: original RStudio evidence (30 images).
- `rapport/`: editable English academic report and textual statistical summaries.
- `scripts/export_figures.R`: optional Base R companion script that exports the remaining figures.

## How to run

Install R and optionally RStudio. No additional R packages are required. Open `scripts/TPE_Statistique.R` in RStudio. The original script contains an absolute `setwd()` path specific to its author's machine. On another machine, adapt that path in a local copy to the project root, restart R, and source the script. The original tracked file remains unchanged.

To regenerate the additional figures directly with Base R, open a terminal in the repository root and run:

```bash
Rscript scripts/export_figures.R
```

The original histogram and screenshots were supplied by the student. The additional PNGs and key-indicator CSV were reconstructed from the same original data and the plotting/statistical expressions in modules 14–16 using Python because R was unavailable in the preparation environment. The companion R export script was prepared but could not be executed here. Plot layouts may differ slightly from R. The dashboard deliberately preserves the three panels of the original script.

## Interpretation

A final grade of at least 10/20 is used as an analytical success threshold. The study is descriptive: correlations do not demonstrate causal effects, and the results should not be generalized beyond the dataset without further evidence.

## Report status

The first page is intentionally blank for the group cover page. The PDF and the original RStudio screenshot for module 16 still need to be added before final submission.
