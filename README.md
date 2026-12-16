# shinysapfluxr <img src="inst/app/www/shiny_sapfluxr.png" align="right" width="139" height="139"/>

<!-- badges: start -->

[![Lifecycle: experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental) [![License: GPL-3](https://img.shields.io/badge/License-GPL%20v3-blue.svg)](https://www.gnu.org/licenses/gpl-3.0)

<!-- badges: end -->

An interactive interface to the [sapfluxr](https://github.com/neez777/sapfluxr) package for heat pulse sap flow analysis. Every number the app shows comes from a sapfluxr function, and the analysis can be exported as an R script that repeats it exactly.

## What it does

| Page | sapfluxr functions |
|---|---|
| **Data input** › Site | `site_standard_tz()`: the site's local standard time becomes the analysis time zone |
| **Data input** › Heat pulse data | `read_heat_pulse()` for raw temperature traces (ICT text exports and SFM `.bin` files, generic CSV), or `read_velocity()` for velocities calculated by the logger (ICT SFM1, Implexx/Edaphic TOA5, generic CSV); `find_deployments()`, `select_deployment()`; `fix_clock_drift()`, `estimate_clock_offset()`, `apply_clock_offset()` |
| **Data input** › Weather, Dendrometer, Soil moisture | `read_weather()`, `read_series()`; for dendrometers, `clean_dendro()` and `dendro_jumps()` (Sensor checks) |
| **Data input** › Trim days | `summarise_data_availability()`, `select_common_days()`, `trim_to_days()` |
| **Setup** | probe and wood presets or YAML files, editable; `sapflow()` creates the analysis |
| **Processing** | `calc_velocity()`, `flag_quality()`, `fill_gaps()`, `find_zero_flow()`, `correct_spacing()`, `correct_wound()`, `calibrate_methods()`, `apply_sdma()`, `calc_flux_density()`, `integrate_flux()`, `aggregate_flux()` |
| **Explore** | interactive velocity plot; click a point to see its pulse trace; publication figures with `plot_figure()` |
| **Script & export** | `write_script()` as a zip with the settings files; CSV of any table; the analysis object as `.rds` |

Each processing page says whether its step has run, is ready, or can't run yet and why (for example, calibration is not needed when the data hold HRM only). Running a step again replaces its result and removes the results of later steps, so nothing downstream is ever stale.

## User guide

**User guide** in the app's sidebar opens a walkthrough of every page on the example data, with screenshots, explaining the choices on each page and why they are offered. The same guide is the `app-guide` article on the package website (`vignettes/articles/app-guide.Rmd`).

## Installing and running the app

The app needs R 4.4.0 or later. Install it from GitHub; this also installs [sapfluxr](https://github.com/neez777/sapfluxr) 1.0.0 or later from GitHub if you do not have it:

``` r
if (!require(remotes)) install.packages("remotes")
remotes::install_github("neez777/shiny-sapfluxr")
```

sapfluxr includes compiled C++ code, so building it needs [Rtools](https://cran.r-project.org/bin/windows/Rtools/) on Windows (the version matching your R) or the Xcode Command Line Tools on macOS (`xcode-select --install`).

Then start the app:

``` r
shinysapfluxr::run_app()
```

Turn on **Demo mode** at the top right to load the example data that ships with sapfluxr. After updating either package, restart R before running the app again.

### Running from the source

From a folder holding both `sapfluxr` and `shiny-sapfluxr` side by side, open `shiny-sapfluxr` in RStudio and press **Run App** on `app.R`, or run:

``` r
shiny::runApp("shiny-sapfluxr")
```

If the installed sapfluxr is older than the app needs, `app.R` loads the sapfluxr source next to it instead, leaving the installed copy alone.

## The reproducible script

The script is built from the analysis history recorded by sapfluxr, not written by the app, so it always matches what was run. Uploaded files appear under their original names. Probe or wood settings edited in the app are saved as YAML files that come with the script in the download.
