# MCDM Shiny App

An R Shiny application, developed in RStudio, for conducting multi-criteria decision-making (MCDM) and structural modelling analyses in one place.

## Planned scope

| Module | What it does |
|---|---|
| **AHP** (Analytic Hierarchy Process) | Pairwise comparison matrices, priority weights, consistency index/ratio |
| **Fuzzy AHP** | Triangular fuzzy pairwise comparisons, fuzzy weights, defuzzification and ranking |
| **Fuzzy Delphi** | Aggregation of expert opinions with fuzzy numbers, threshold-based screening of criteria |
| **ISM** (Interpretive Structural Modelling) | Structural self-interaction matrix (SSIM), reachability matrix, transitivity, level partitioning, digraph |
| **TISM** (Total Interpretive Structural Modelling) | ISM extended with interpretation of links and transitive links |
| **MICMAC** | Driving power vs. dependence power analysis and cluster classification |

## Status

Early setup. The app itself has not been built yet.

## Requirements

- R (>= 4.2) and RStudio
- Packages will be listed here as modules are added (e.g. `shiny`)

## Running the app (once built)

```r
shiny::runApp()
```
