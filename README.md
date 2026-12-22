# nmexplore

<!-- badges: start -->
[![R-CMD-check](https://github.com/nskoch/nmexplore/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/nskoch/nmexplore/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

A Shiny application, companion to [nmpilot](https://github.com/nskoch/nmpilot),
to review the NONMEM runs of a project from a web browser.

## Installation

```r
# install.packages("remotes")
remotes::install_github("nskoch/nmexplore")
```

nmpilot is installed at the same time if needed.

## Use

```r
library(nmexplore)
nm_explore("C:/nm76g64/run/my_project")

# or on the example project of nmpilot, without NONMEM
nm_explore(system.file("extdata", "example", package = "nmpilot"))
```

The application has five views:

| View | Content | nmpilot function |
|---|---|---|
| Runs | Table of all runs: status, OFV, dOFV, parameters, AIC, BIC, shrinkage, precision; sorting, search, status filter | `nm_extract_runs()` |
| Run | Summary, parameter estimates and diagnostic plots of one run | `nm_extract_runs()`, `nm_gof()` |
| Compare | Metrics, Vuong and Clarke tests and plots for two runs | `nm_compare()` |
| Tree | Tree of the models; tap a run to open it | `nm_model_diagram()` |
| VPC | VPC images already in the project (png or jpeg named `*vpc*`) | none |

The project can be read again automatically (every 30 s, 1 min or 5 min);
it is read only when a NONMEM output file has changed.

The application only reads files: it does not launch NONMEM and writes
nothing in the project.

## Roadmap

1. Local review (this version).
2. Remote access with a password (Tailscale) and monitoring of running runs.
3. Launch, relaunch (with a free-text editor of the control stream) and stop runs.
4. Excel export and stand-alone HTML report.
5. Notification on the phone at the end of a run.
