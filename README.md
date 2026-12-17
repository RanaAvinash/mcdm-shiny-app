# MCDM Studio

An R Shiny app for multi-criteria decision-making and structural modelling. It runs six methods in one place, with Excel templates, validation checks, publication-ready figures and a combined report.

| Tab | What it does |
|---|---|
| **Fuzzy Delphi** | Screens candidate factors from linguistic expert ratings (5- or 7-point TFN scale), with defuzzification, a threshold, expert consensus (Cheng and Lin) and threshold sensitivity. Supports several Delphi rounds: save each round, send experts a next-round template with the group feedback, compare scores across rounds and check when the panel is stable. Accepted factors can be sent to the other tabs. |
| **AHP** | Saaty pairwise matrices for criteria, optional sub-criteria (one level under any criterion) and alternatives, eigenvector or geometric-mean weights, CI/CR per expert and aggregated, AIJ or AIP group aggregation, revision hints for inconsistent matrices, global ranking and one-way sensitivity. |
| **Fuzzy AHP** | The same judgements as triangular fuzzy numbers, combined by fuzzy geometric mean and weighted with Buckley's method (default) or Chang's extent analysis, with a side-by-side comparison against crisp AHP. |
| **ISM** | SSIM (V, A, X, O) for one expert or a group, initial and final reachability matrices (1* for transitive links), level partitions, conical matrix, driving and dependence power, and a level-based digraph (interactive, with hover details, plus a static version for papers). |
| **TISM** | Adds an interpretation to every link of the ISM digraph and lets you keep significant transitive links; draws the interpretive digraph with a numbered link key. |
| **MICMAC** | Driving vs dependence plot with the four clusters (autonomous, dependent, linkage, independent), from the ISM result or an uploaded 0/1 matrix. |

The **Project** tab saves and reloads a whole study (`.rds`), exports every result table to one Excel workbook, and builds an HTML or Word report.

## Requirements

- R 4.2 or newer, and RStudio (RStudio ships pandoc, which the report needs).
- Packages: `shiny`, `bslib`, `DT`, `rhandsontable`, `readxl`, `openxlsx`, `igraph`, `ggplot2`, `ggrepel`, `plotly`, plus `rmarkdown`, `knitr` and `svglite` for reports and SVG export, and `pkgload` to run from source.

```r
install.packages(c("shiny", "bslib", "DT", "rhandsontable", "readxl", "openxlsx",
                   "igraph", "ggplot2", "ggrepel", "plotly", "rmarkdown", "knitr", "svglite",
                   "pkgload", "testthat"))
```

## Running the app

Open the project folder in RStudio, open `app.R` and click **Run App**. Or, from the R console in the project folder:

```r
shiny::runApp()
```

To install it as a package and run it from anywhere:

```r
# from the project folder
install.packages(".", repos = NULL, type = "source")
mcdmapp::run_app()
```

## Quick start

1. Open a method tab and click **Load example** to see a worked, made-up example.
2. For your own study, click **Template**, fill in the yellow cells of the Excel file, and upload it. You can also type straight into the grids; pairwise matrices and SSIMs need only the upper triangle.
3. Click **Run**. Results, checks and charts appear in the tabs; each table and chart has its own download buttons (Excel, PNG, SVG, PDF).
4. Use **Project** to save your work and download the full report.

## Code layout

| Path | Contents |
|---|---|
| `R/fct_*.R` | The maths for each method, as plain R functions with no Shiny code (`fdelphi_run()`, `ahp_run()`, `fahp_run()`, `ism_run()`, `tism_run()`, `micmac_run()`). These can be used from scripts too. |
| `R/mod_*.R` | One Shiny module per tab. |
| `R/utils_io.R` | Excel templates, file reading and result export. |
| `R/utils_plot.R` | ggplot2 charts, the static ISM/TISM digraph and the MICMAC plot. |
| `R/utils_plotly.R` | The interactive ISM/TISM digraph. |
| `R/data_examples.R` | The illustrative example studies. |
| `inst/reports/report.Rmd` | The report template. |
| `tests/testthat/` | Unit tests, including textbook benchmarks and cross-checks against igraph. |

Run the tests with `devtools::test()`.

## Using the functions from R

```r
library(mcdmapp)
A <- ahp_complete(matrix(c(1, 3, 5, NA, 1, 3, NA, NA, 1), 3, byrow = TRUE))
ahp_weights(A)            # weights 0.637, 0.258, 0.105; CR = 0.033

res <- ism_run(example_ism()$ssims)
res$levels
micmac_run(res$frm)
```

## Method notes and defaults

- **Fuzzy Delphi:** aggregation l = min, m = geometric mean, u = max (other options in the app), centre-of-area defuzzification, threshold 0.7. Consensus: vertex distance d <= 0.2 for at least 75% of experts.
- **Fuzzy Delphi rounds:** a factor is stable when its score moves by at most 0.1 from the round before and at most 15% of experts change their rating (both adjustable on the Rounds tab). You can stop when every factor in the latest round is stable. Rounds are compared by expert id, so keep the same ids from round to round.
- **AHP:** Saaty's random index for n = 1 to 15; CR <= 0.10 is acceptable. With sub-criteria, a sub-criterion's global weight is its local weight times its parent's weight, and alternatives are compared under each sub-criterion instead of under the parent. A criterion needs at least two sub-criteria. In the Excel template, list them on the `subcriteria` sheet (id, name, parent).
- **Fuzzy AHP:** default scale 1 = (1,1,1), k = (k-1, k, k+1) for k = 2 to 8, 9 = (9,9,9); consistency is checked on the aggregated middle-value matrix.
- **Digraphs:** the Digraph tab shows an interactive view (zoom, pan, hover for driving/dependence power and TISM interpretations). Downloads use the static ggplot2 version, which is the one to put in a paper.
- **ISM:** group SSIMs keep a link when at least the chosen share of experts (default half) reports it. Transitivity uses Warshall's algorithm. The digraph keeps links that survive transitive reduction; factors in a cycle share a level.
- **MICMAC:** both axes are split at n / 2; you choose whether a value exactly on the line counts as low or high.
