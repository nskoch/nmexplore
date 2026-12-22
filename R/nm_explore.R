#' Explore the NONMEM runs of a project in a web browser
#'
#' Starts a 'shiny' application that reads the runs of a project with
#' [nmpilot::nm_extract_runs()] and shows them in five views:
#'
#' * **Runs**: table of all runs (status, OFV, dOFV, number of parameters,
#'   AIC, BIC, shrinkage, precision), with sorting and filters;
#' * **Run**: summary and parameter estimates of the selected run, and its
#'   diagnostic plots ([nmpilot::nm_gof()]);
#' * **Compare**: comparison of two runs ([nmpilot::nm_compare()]);
#' * **Tree**: tree of the models ([nmpilot::nm_model_diagram()]); a click on
#'   a run opens it in the Run view;
#' * **VPC**: images of visual predictive checks already present in the
#'   project (files whose name contains "vpc").
#'
#' The application only reads files: it does not launch NONMEM and writes
#' nothing in the project. The project can be read again automatically: it
#' is read only if a NONMEM output file has changed.
#'
#' @param dir Directory of the project (default: the working directory).
#'   It can be changed in the application.
#' @param port Port of the application. `NULL` (default) lets 'shiny'
#'   choose one.
#' @param launch.browser Open the application in the web browser
#'   (default: `TRUE` in an interactive session).
#'
#' @return Called for its side effect (runs the application until it is
#'   stopped). Returns invisibly what [shiny::runApp()] returns.
#'
#' @examples
#' if (interactive()) {
#'   ex <- system.file("extdata", "example", package = "nmpilot")
#'   nm_explore(ex)
#' }
#'
#' @export
nm_explore <- function(dir = getwd(), port = NULL,
                       launch.browser = interactive()) {
  dir <- normalizePath(dir, winslash = "/", mustWork = FALSE)
  app <- nmx_app(dir)
  invisible(shiny::runApp(app, port = port, launch.browser = launch.browser))
}

#' The 'shiny' application object
#'
#' Returns the application started by [nm_explore()], without running it,
#' for example to deploy it or to test it.
#'
#' @inheritParams nm_explore
#' @return A `shiny.appobj`.
#' @export
nmx_app <- function(dir = getwd()) {
  shiny::shinyApp(ui = nmx_ui(dir), server = nmx_server(dir))
}
