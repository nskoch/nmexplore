# nmexplore

<!-- badges: start -->
[![R-CMD-check](https://github.com/nskoch/nmexplore/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/nskoch/nmexplore/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

A Shiny application, companion to [nmpilot](https://github.com/nskoch/nmpilot),
to review, edit and launch the NONMEM runs of a project from a web browser.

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

To close it, press Quit in the Project panel (or Esc in the R console).
Closing the browser tab does not stop the application.

NONMEM is needed only to launch runs: its launcher is found in
`C:/nm7*/run`, or given with `nmfe_path = "C:/nm76g64/run/nmfe76.bat"`.

## From a phone or another computer

Install [Tailscale](https://tailscale.com) on the computer that runs NONMEM and
on the phone, with the same account, then on the computer:

```r
nm_explore("C:/nm76g64/run/my_project", remote = TRUE)
```

A password is asked for; open the address shown in the browser of the phone.
The application listens only on the Tailscale address: it cannot be reached
from the Internet or from the local network. Whoever has the password can run
code on the computer. The computer must not go to sleep, and R must stay open.

The application has ten views:

| View | Content | nmpilot function |
|---|---|---|
| Runs | Table of all runs: description, parent, status, OFV, dOFV, AIC, BIC, shrinkage, precision | `nm_extract_runs()`, `nm_runs_table()` |
| Run | Summary, estimates, diagnostic plots, control stream, role of the parameters | `nm_extract_runs()`, `nm_gof()`, `nm_identify_parameters()` |
| Edit | Change, check, save (new run or same run) and launch a control stream | `nm_ctl_check()`, `nm_ctl_mu()`, `nm_ctl_iov()`, `nm_ctl_m3()`, `nm_run()` |
| Analyses | Launch a VPC, a bootstrap, a jackknife, a likelihood profile, proposals to improve the model | `nm_vpc_ctl()`, `nm_bootstrap()`, `nm_jackknife()`, `nm_profile()`, `nm_optimize_base()`, `nm_cores()` |
| Jobs | State, messages and results of what was launched | |
| Covariates | EBE against covariates, screening, Wasserstein test | `nm_optimize_base()`, `nm_wasserstein()` |
| Compare | Metrics, Vuong and Clarke tests and plots for two runs; parameters of several runs | `nm_compare()`, `nm_compare_runs()` |
| Tree | Tree of the models; tap a run to open it | `nm_model_diagram()` |
| VPC | VPC and pc-VPC of a run; VPC images already in the project | `nm_vpc()` |
| Data | Check, summary and plot of the data set of a run | `nm_check_dataset()`, `nm_summary()`, `nm_read_csv()`, `nm_plot_dv()` |

The project can be read again automatically (every 30 s, 1 min or 5 min);
it is read only when a NONMEM output file has changed.

Reading a project writes nothing in it. The files of the application (jobs,
analyses, copies of the control streams that were replaced) are in the folder
`_nmexplore` of the project.

## Roadmap

1. Local review (done).
2. Remote access with a password (Tailscale, done) and monitoring of running runs.
3. Launch and relaunch with a free-text editor (done); stop runs, queue.
4. Excel export and stand-alone HTML report.
5. Notification on the phone at the end of a run.
