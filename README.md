# EMA (Ecological Modelling Assistant)

## 🚀 [Launch App in Browser (No R Needed)](https://padf05.github.io/eco-stats-assistant/)

**[https://padf05.github.io/eco-stats-assistant/](https://padf05.github.io/eco-stats-assistant/)**

Click the link and EMA runs entirely in your web browser through
[Shinylive](https://posit-dev.github.io/r-shinylive/) and webR: no R, RStudio or installation needed,
and uploaded CSV files never leave your computer. The **first visit takes about a minute** while R
and its packages download into the browser; later visits are faster because the browser keeps them.
Heavier models (for example the Lotka-Volterra fit) take a little longer than in RStudio.

## Run Locally in RStudio (Full Package Support & Fast Performance)

With R installed, run this in the RStudio console. It installs the packages, downloads the app from
GitHub and starts it:

```r
install.packages(c("shiny", "bslib", "bsicons", "DT", "ggplot2", "car", "lmtest",
                   "sandwich", "MASS", "performance", "glmmTMB", "DHARMa", "mgcv", "moments",
                   "lme4", "vegan", "deSolve"))
shiny::runGitHub("eco-stats-assistant", "Padf05")
```

A "glass-box" Shiny app for ecology students: pick a dataset, pick a test or an ecological
model (ordination, species distribution, count models, population ODEs), and the app
checks the assumptions, chooses the method, explains why in plain English, and gives you
the exact R code (downloadable as a `.R` script).

See `CLAUDE.md` for the full specification.

## Run a downloaded copy

Open PowerShell in this folder and run:

```powershell
& "C:\Program Files\R\R-4.6.1\bin\Rscript.exe" -e "shiny::runApp('.', launch.browser = TRUE)"
```

Or open `app.R` in RStudio and click **Run App**.

## Run the tests

```powershell
& "C:\Program Files\R\R-4.6.1\bin\Rscript.exe" -e "testthat::test_dir('tests/testthat')"
```

## Packages

```r
install.packages(c("shiny", "bslib", "bsicons", "DT", "ggplot2", "car", "lmtest",
                   "sandwich", "MASS", "performance", "glmmTMB", "DHARMa", "mgcv", "moments",
                   "lme4", "vegan", "deSolve", "testthat", "withr"))
```

## Layout

| Path | What it does |
|---|---|
| `app.R` | Entry point (Shinylive, `runGitHub()`, RStudio Run App); it runs `EMA.R` |
| `EMA.R` | Shiny UI (bslib) and reactive wiring only |
| `R/data_profiler.R` | CSV loading, NA tracking, column types, ecological signatures |
| `R/csv_import.R` | Import dialog logic: detects delimiter, decimal mark, header and encoding, writes the `read.csv()` call, warns when a file looks misread |
| `R/stats_engine.R` | Assumption-first decision tree: correlation, group comparisons, regression |
| `R/eco_models.R` | Ecological models (NMDS, CCA/RDA, binomial SDM, Poisson/NB/ZINB, logistic & Lotka-Volterra ODEs) and their ranking |
| `R/plot_builder.R` | ggplot2 code for each test (the plot is drawn by running the shown code) |
| `R/script_exporter.R` | Wraps the code into a standalone `.R` script |
| `data/` | Sample datasets (stream invertebrates, dune community, population time series); regenerate with `Rscript data-raw/make_sample_data.R` |
| `tests/testthat/` | Unit tests |
| `.github/workflows/deploy-app.yaml` | Rebuilds the browser version with `shinylive::export()` and publishes it to GitHub Pages on every push to `main` |
