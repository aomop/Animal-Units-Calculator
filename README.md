# Animal Units Calculator

An R Shiny app (packaged as `aucalc`) for estimating grazing animal units (AUs)
from clip-plot vegetation samples. In the app it appears as the
**Pteoptaye Grazing Calculator**.

## Key features
- Upload an Excel workbook (`.xlsx`/`.xls`) and choose the sheet to analyze
- Pick the grass % and dry weight columns; the app guesses sensible defaults
- Grass values given as proportions (0–1) are converted to percents, and values
  outside 0–100 are clamped
- Enter pasture acreage, a limit factor (10–100% of forage available to
  grazing animals, default 40%) and an annual intake basis per AU
- Calculate AUs on demand; results are flagged as stale when inputs change
- Review the cleaned samples in a table
- Download a clean CSV whose first line records the unit name, acreage, usable
  samples, limit factor, intake and conversion constant
- A **Cheer me up** button shows a random motivational GIF (via
  [`cheerfulgif`](https://github.com/aomop/cheerfulgif))

## The calculation

$$
\text{AUs} = \frac{A \cdot L \cdot \sum_{i=1}^{n} (w_i \cdot g_i \cdot K)}{C \cdot n}
$$

| Symbol | Meaning |
| --- | --- |
| $A$ | pasture acreage |
| $L$ | limit factor, the share of forage available to grazing animals (0.1–1.0) |
| $w_i$ | dry weight of sample $i$, in grams per ft² |
| $g_i$ | grass proportion of sample $i$ (0–1) |
| $K$ | 96.033, converts grams per ft² to pounds per acre |
| $C$ | pounds of forage one AU eats per year: 10,950 (3.0% of body weight) or 9,490 (2.6%) |
| $n$ | number of usable samples (rows with both grass % and dry weight) |

Samples are assumed to come from 1 ft² plots with weights in grams.

## Requirements
- R (4.4 or later recommended)
- Packages listed under `Imports` in `DESCRIPTION`: shiny, bslib, DT, dplyr,
  readxl, janitor, rlang, magrittr and cheerfulgif
- `pkgload`, used by `app.R` to load the package

`cheerfulgif` is not on CRAN. Install it from GitHub:

```r
install.packages(c("remotes", "pkgload"))
remotes::install_github("aomop/cheerfulgif")
remotes::install_deps()   # installs the rest of DESCRIPTION's Imports
```

## Running the app
From the project root in R:

```r
shiny::runApp()
```

`app.R` calls `pkgload::load_all()` and then `aucalc::run_app()`. In RStudio,
open `aucalc.Rproj`, then open `app.R` and click **Run App**.

## Usage
1. Upload an Excel file and choose the sheet.
2. Optionally enter a unit name.
3. Check the grass % and dry weight columns the app picked.
4. Enter pasture acreage, choose the limit factor and the intake basis.
5. Click **Calculate**.
6. Review the AU value and the cleaned data, then download the clean CSV if
   needed.

## Project structure
- `app.R` loads the package and launches the app
- `R/run_app.R` exports `run_app()`
- `R/app_ui.R`, `R/app_server.R` hold the top-level UI and server
- `R/mod_data.R` handles upload, sheet and column selection, and cleaning
- `R/mod_params.R` handles acreage, limit factor, intake and the Calculate button
- `R/mod_results.R` does the AU calculation, summary, formula display and CSV export
- `R/mod_table.R` shows the cleaned data table
- `tools/deploy_app.R` deploys to shinyapps.io with rsconnect
- `man/` holds roxygen2-generated documentation

## Deployment
The app is published to shinyapps.io as `GrazingCalculator`. With the
`rsconnect` account configured and all dependencies installed locally, run:

```r
source("tools/deploy_app.R")
```

## Contributing
Authored by **Sam Swanson**. Please open an issue or pull request for improvements.

## License
This project is licensed under the [MIT License](LICENSE.md).

## Citation
If you use this app in research, please cite it as:
> Swanson, S. (2025). *Animal Units Calculator*. R package / Shiny application.
> https://github.com/aomop/Animal-Units-Calculator
