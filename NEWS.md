# nmexplore 0.0.0.9005

* A page whose connection was cut (a phone that left the browser) comes back
  by itself, on the same project, view and run. When the Edit view holds a text
  not saved, the page is kept and a message asks before it is reloaded.
* Display on a phone: tables with a single header, main columns first, Project
  panel closed until it is opened, menu closed after a choice.
* Edit view on a phone: no automatic capitals or corrections, and straight
  quotes and hyphens instead of the typographic ones of the keyboard.

# nmexplore 0.0.0.9004

* Remote access: `nm_explore(dir, remote = TRUE)` opens the application to
  the other devices of a Tailscale network (phone, tablet, other computer).
  It listens only on the Tailscale address of the computer and always asks
  for a password (at least 8 characters, five attempts per minute).
  `nmx_app()`: new argument `password`.
* From another device, Quit asks for a confirmation.

# nmexplore 0.0.0.9003

* Fix: with several DV columns in the data file and none named `DV`, the
  application was blocked by a question in the R console. The column read as
  `DV` by `$INPUT` is used; another one can be chosen in the Data view. The
  data set is read only when this view is open.

# nmexplore 0.0.0.9002

* Button Quit in the Project panel: stops the application from the browser.
  A confirmation is asked when the Edit view holds changes not saved.

# nmexplore 0.0.0.9001

* Run view: control stream of the run and role of its parameters
  (`nm_identify_parameters()`).
* New view Edit: the control stream of a run is changed in a text editor,
  checked (`nm_ctl_check()`), transformed (`nm_ctl_mu()`, `nm_ctl_iov()`,
  `nm_ctl_m3()`), saved as a new run (with its parent) or in place of the
  former one (a copy is kept), and launched (`nm_run()`).
* New view Analyses: VPC, bootstrap, jackknife, likelihood profile and
  proposals to improve the model (`nm_vpc_ctl()`, `nm_bootstrap()`,
  `nm_jackknife()`, `nm_profile()`, `nm_optimize_base()`).
* New view Jobs: state, messages and results of what was launched. Each job
  is a separate R process, whose state is read on disk.
* New view Covariates: EBE against covariates, screening of all the ETAs and
  covariates, Wasserstein test (`nm_wasserstein()`).
* New view Data: check, summary and plot of the data set of a run.
* VPC view: VPC and pc-VPC drawn by `nm_vpc()`, besides the existing images.
* Compare view: parameters of several runs (`nm_compare_runs()`). Runs view:
  description, parent and dOFV from the parent (`nm_runs_table()`).
* `nm_explore()` and `nmx_app()`: new argument `nmfe_path`.
* The application now writes in the project, only when a control stream is
  saved or something is launched (folder `_nmexplore`, and the runs).

# nmexplore 0.0.0.9000

* First version (phase 1 of the specification): `nm_explore()` reads the
  runs of a project with nmpilot and shows them in five views (Runs, Run,
  Compare, Tree, VPC). Local use only; the application reads files and
  writes nothing.
