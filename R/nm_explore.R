#' Explore the NONMEM runs of a project in a web browser
#'
#' Starts a 'shiny' application that reads the runs of a project with
#' [nmpilot::nm_extract_runs()], shows them, and launches NONMEM through
#' 'nmpilot'. The views are:
#'
#' * **Runs**: table of all runs (status, OFV, dOFV, number of parameters,
#'   AIC, BIC, shrinkage, precision), with sorting and filters;
#' * **Run**: summary and parameter estimates of the selected run, and its
#'   diagnostic plots ([nmpilot::nm_gof()]), its control stream and the role
#'   of its parameters ([nmpilot::nm_identify_parameters()]);
#' * **Edit**: text editor of the control streams, with the checks of
#'   [nmpilot::nm_ctl_check()] and the changes made by [nmpilot::nm_ctl_mu()],
#'   [nmpilot::nm_ctl_iov()] and [nmpilot::nm_ctl_m3()]; the text is saved as
#'   a new run or in place of the former one, and launched with
#'   [nmpilot::nm_run()];
#' * **Analyses**: VPC ([nmpilot::nm_vpc_ctl()]), bootstrap
#'   ([nmpilot::nm_bootstrap()]), jackknife ([nmpilot::nm_jackknife()]),
#'   likelihood profile ([nmpilot::nm_profile()]) and proposals to improve
#'   the model ([nmpilot::nm_optimize_base()]);
#' * **Jobs**: state, messages and results of everything launched;
#' * **Covariates**: empirical Bayes estimates (EBE) against the covariates,
#'   and Wasserstein test ([nmpilot::nm_wasserstein()]);
#' * **Data**: check, summary and plot of the data set of a run
#'   ([nmpilot::nm_check_dataset()], [nmpilot::nm_summary()],
#'   [nmpilot::nm_plot_dv()]);
#' * **Compare**: comparison of two runs ([nmpilot::nm_compare()]) and
#'   parameters of several runs side by side ([nmpilot::nm_compare_runs()]);
#' * **Tree**: tree of the models ([nmpilot::nm_model_diagram()]); a click on
#'   a run opens it in the Run view;
#' * **VPC**: VPC and pc-VPC ([nmpilot::nm_vpc()]) from the simulations of a
#'   run, and images already present in the project (files whose name contains
#'   "vpc").
#'
#' Reading a project writes nothing in it. A file is written only when a
#' control stream is saved or something is launched; the files of the
#' application itself (jobs, analyses, copies of the control streams that were
#' replaced) are in the folder `_nmexplore` of the project. What is launched
#' runs in a separate R process, which does not need the application.
#'
#' To close the application, press Quit in the Project panel (or Esc in the R
#' console); closing the browser tab does not stop it.
#'
#' @section Remote access:
#' With `remote = TRUE`, the application can be opened from the other devices
#' of your 'Tailscale' network (<https://tailscale.com>), such as a phone. It
#' listens only on the Tailscale address of this computer: it cannot be
#' reached from the Internet or from the other devices of the local network.
#' 'Tailscale' must be connected on both sides.
#'
#' A password is always asked for, at least 8 characters. Whoever has it can
#' launch NONMEM, hence run any code on this computer: do not reuse a password
#' and do not share it. Do not write it in a script; without `password`, it is
#' asked for when the application starts. After five wrong passwords, all are
#' refused for one minute. A browser is remembered for 7 days, or until the
#' application is stopped.
#'
#' The computer must not go to sleep, and R must stay open.
#'
#' @param dir Directory of the project (default: the working directory).
#'   It can be changed in the application.
#' @param port Port of the application. `NULL` (default) lets 'shiny'
#'   choose one, or 3838 with `remote = TRUE`.
#' @param launch.browser Open the application in the web browser
#'   (default: `TRUE` in an interactive session).
#'
#' @param nmfe_path Path of the NONMEM launcher (e.g.
#'   `"C:/nm76g64/run/nmfe76.bat"`), needed only to launch runs. It can be
#'   changed in the application. `NULL` (default): the option
#'   `nmexplore.nmfe`, otherwise the most recent launcher found in the usual
#'   folders (`C:/nm7*/run` on Windows).
#' @param remote Open the application to the other devices of your Tailscale
#'   network (default `FALSE`: this computer only). See Remote access.
#' @param password Password of the remote access. `NULL` (default): the option
#'   `nmexplore.password`, otherwise it is asked for.
#'
#' @return Called for its side effect (runs the application until it is
#'   stopped). Returns invisibly what [shiny::runApp()] returns.
#'
#' @examples
#' if (interactive()) {
#'   ex <- system.file("extdata", "example", package = "nmpilot")
#'   nm_explore(ex)
#' }
#' \dontrun{
#' # from a phone of the same Tailscale network; the password is asked for
#' nm_explore("C:/nm76g64/run/my_project", remote = TRUE)
#' }
#'
#' @export
nm_explore <- function(dir = getwd(), port = NULL,
                       launch.browser = interactive(), nmfe_path = NULL,
                       remote = FALSE, password = NULL) {
  dir <- normalizePath(dir, winslash = "/", mustWork = FALSE)
  if (isTRUE(remote)) {
    ip <- .nmx_tailscale_ip()
    if (is.na(ip)) {
      stop("Remote access needs Tailscale, installed and connected on this computer.",
           call. = FALSE)
    }
    password <- .nmx_password(password)
    if (is.null(port)) port <- 3838L
    app <- nmx_app(dir, nmfe_path = nmfe_path, password = password)
    message(sprintf("nmexplore is open to your Tailscale network: http://%s:%d", ip,
                    as.integer(port)))
    return(invisible(shiny::runApp(app, port = port, host = ip,
                                   launch.browser = launch.browser)))
  }
  if (!is.null(password)) {
    stop("password is used only with remote = TRUE.", call. = FALSE)
  }
  app <- nmx_app(dir, nmfe_path = nmfe_path)
  invisible(shiny::runApp(app, port = port, launch.browser = launch.browser))
}

#' The 'shiny' application object
#'
#' Returns the application started by [nm_explore()], without running it,
#' for example to deploy it or to test it.
#'
#' @inheritParams nm_explore
#' @param password `NULL` (default): no password. Otherwise the application
#'   asks for it (at least 8 characters).
#' @return A `shiny.appobj`.
#' @export
nmx_app <- function(dir = getwd(), nmfe_path = NULL, password = NULL) {
  if (is.null(password)) {
    return(shiny::shinyApp(ui = nmx_ui(dir, nmfe_path), server = nmx_server(dir)))
  }
  .nmx_protected_app(ui = function() nmx_ui(dir, nmfe_path),
                     server = nmx_server(dir, remote = TRUE),
                     auth = .nmx_auth(.nmx_password(password)))
}
