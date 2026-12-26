#' User interface of the application
#'
#' @inheritParams nm_explore
#' @return A 'shiny' UI object.
#' @keywords internal
#' @export
nmx_ui <- function(dir = getwd(), nmfe_path = NULL) {
  nmfe <- if (is.null(nmfe_path)) .nmx_find_nmfe() else nmfe_path
  refresh_choices <- c("Off" = "0", "30 s" = "30", "1 min" = "60",
                       "5 min" = "300")

  project_sidebar <- bslib::sidebar(
    title = "Project",
    width = 300,
    shiny::textInput("dir", "Directory", value = dir, width = "100%"),
    shiny::actionButton("scan", "Read project", class = "btn-primary",
                        width = "100%"),
    shiny::selectInput("refresh", "Read again automatically",
                       choices = refresh_choices, selected = "0"),
    shiny::uiOutput("scan_info"),
    shiny::textInput("nmfe", "NONMEM launcher (nmfe)", value = nmfe,
                     width = "100%"),
    shiny::uiOutput("nmfe_info"),
    shiny::actionButton("quit", "Quit", class = "btn-outline-danger",
                        width = "100%")
  )

  bslib::page_navbar(
    title = "nmexplore",
    id = "view",
    theme = bslib::bs_theme(version = 5),
    sidebar = project_sidebar,
    fillable = FALSE,
    header = shiny::tags$head(
      # last page, once the application is stopped (a browser lets a page close
      # its tab only in some cases)
      shiny::tags$script(shiny::HTML(
        "$(function() {
           Shiny.addCustomMessageHandler('nmx_quit', function(text) {
             $(document.body).empty().append(
               $('<style>').text('#shiny-disconnected-overlay { display: none; }'),
               $('<p id=\"nmx_closed\" class=\"p-5 fs-5\">').text(text));
             window.close();
           });
         });")),
      shiny::tags$style(shiny::HTML(
      "#ctl_text, pre.shiny-text-output { font-family: Consolas, Menlo, monospace;
         font-size: 0.85rem; }
       #ctl_text { white-space: pre; overflow-x: auto; }
       pre.shiny-text-output { max-height: 480px; overflow: auto; }"))),

    bslib::nav_panel(
      "Runs", value = "runs",
      bslib::card(
        bslib::card_header("Runs of the project"),
        shiny::checkboxGroupInput(
          "status_filter", "Status", inline = TRUE,
          choices = c("converged, covariance OK", "converged, no covariance",
                      "minimization failed", "no result"),
          selected = c("converged, covariance OK", "converged, no covariance",
                       "minimization failed", "no result")),
        shiny::p(class = "text-muted small",
                 "Tap a row to open the run."),
        DT::DTOutput("runs_table", fill = FALSE)
      )
    ),

    bslib::nav_panel(
      "Run", value = "run",
      shiny::selectInput("run", "Run", choices = NULL),
      bslib::layout_columns(
        col_widths = bslib::breakpoints(sm = 12, lg = c(5, 7)),
        bslib::card(bslib::card_header("Summary"),
                    DT::DTOutput("run_summary", fill = FALSE)),
        bslib::card(bslib::card_header("Parameter estimates"),
                    DT::DTOutput("run_params", fill = FALSE))
      ),
      bslib::card(
        bslib::card_header("Diagnostic plots"),
        shiny::selectInput("gof_type", "Plot", choices = NULL),
        shiny::uiOutput("gof_message"),
        shiny::plotOutput("gof_plot", height = "420px")
      ),
      bslib::card(
        bslib::card_header("Control stream"),
        shiny::uiOutput("run_ctl_info"),
        shiny::verbatimTextOutput("run_ctl", placeholder = TRUE),
        shiny::div(shiny::actionButton("run_edit", "Edit or launch this run",
                                       class = "btn-primary"))
      ),
      bslib::card(
        bslib::card_header("Role of the parameters"),
        DT::DTOutput("run_roles", fill = FALSE)
      )
    ),

    .nmx_ui_edit(),
    .nmx_ui_analyses(),
    .nmx_ui_jobs(),
    .nmx_ui_covariates(),

    bslib::nav_panel(
      "Compare", value = "compare",
      bslib::layout_columns(
        col_widths = bslib::breakpoints(sm = 12, md = c(5, 5, 2)),
        shiny::selectInput("cmp_a", "Run A", choices = NULL),
        shiny::selectInput("cmp_b", "Run B", choices = NULL),
        shiny::div(style = "padding-top: 32px;",
                   shiny::actionButton("cmp_go", "Compare",
                                       class = "btn-primary"))
      ),
      shiny::uiOutput("cmp_message"),
      bslib::layout_columns(
        col_widths = bslib::breakpoints(sm = 12, lg = c(6, 6)),
        bslib::card(bslib::card_header("Metrics"),
                    DT::DTOutput("cmp_metrics", fill = FALSE)),
        bslib::card(bslib::card_header("Vuong and Clarke tests"),
                    DT::DTOutput("cmp_tests", fill = FALSE))
      ),
      bslib::card(
        bslib::card_header("Plots"),
        shiny::selectInput(
          "cmp_type", "Plot",
          choices = c("parameters", "cwres_scatter", "npde_scatter",
                      "iofv_caterpillar", "delta_density", "qq_npde",
                      "gain_map", "overlay_gof", "bootstrap",
                      "eta_scatter")),
        shiny::plotOutput("cmp_plot", height = "420px")
      ),
      bslib::card(
        bslib::card_header("Parameters of several runs"),
        bslib::layout_columns(
          col_widths = bslib::breakpoints(sm = 12, md = c(8, 4)),
          shiny::selectInput("par_runs", "Runs", choices = NULL,
                             multiple = TRUE, width = "100%"),
          shiny::selectInput("par_what", "Shown",
                             choices = c("Estimate (RSE %)" = "format",
                                         "Estimate" = "value",
                                         "RSE (%)" = "rse_pct",
                                         "Shrinkage (%)" = "shrinkage"))
        ),
        DT::DTOutput("par_table", fill = FALSE)
      )
    ),

    bslib::nav_panel(
      "Tree", value = "tree",
      bslib::card(
        bslib::card_header("Tree of the models"),
        shiny::p(class = "text-muted small",
                 "Tap a run to open it."),
        shiny::plotOutput("tree_plot", height = "520px",
                          click = "tree_click")
      )
    ),

    bslib::nav_panel(
      "VPC", value = "vpc",
      bslib::card(
        bslib::card_header("VPC of a run"),
        shiny::uiOutput("vpc_sim_message"),
        bslib::layout_columns(
          col_widths = bslib::breakpoints(sm = 12, md = c(4, 3, 3, 2)),
          shiny::selectInput("vpc_run", "Simulations", choices = NULL),
          shiny::selectInput("vpc_type", "Type",
                             choices = c("VPC" = "1", "pc-VPC" = "2")),
          shiny::selectInput("vpc_bins", "Bins",
                             choices = c("Automatic" = "4", "Quantiles" = "2",
                                         "Nominal times" = "3")),
          shiny::conditionalPanel(
            "input.vpc_bins == '2'",
            shiny::numericInput("vpc_nbins", "Number", 8, min = 2, max = 50))
        ),
        shiny::plotOutput("vpc_plot", height = "480px")
      ),
      bslib::card(
        bslib::card_header("Visual predictive checks found in the project"),
        shiny::selectInput("vpc_file", "Image", choices = NULL,
                           width = "100%"),
        shiny::uiOutput("vpc_message"),
        shiny::imageOutput("vpc_image", height = "auto")
      )
    ),

    .nmx_ui_data()
  )
}

.nmx_cols <- function(...) {
  bslib::layout_columns(col_widths = bslib::breakpoints(sm = 12, md = 4), ...)
}

.nmx_ui_edit <- function() {
  bslib::nav_panel(
    "Edit", value = "edit",
    bslib::card(
      bslib::card_header("Control stream"),
      shiny::selectInput("ctl_run", "Run", choices = NULL),
      shiny::uiOutput("ctl_info"),
      shiny::tagAppendAttributes(
        shiny::textAreaInput("ctl_text", NULL, width = "100%", height = "480px"),
        spellcheck = "false"),
      shiny::div(
        class = "d-flex flex-wrap gap-2",
        shiny::actionButton("ctl_check", "Check"),
        shiny::actionButton("ctl_reload", "Cancel the changes"),
        shiny::actionButton("ctl_launch", "Launch", class = "btn-primary")),
      shiny::verbatimTextOutput("ctl_check_out")
    ),
    bslib::card(
      bslib::card_header("Save"),
      shiny::radioButtons(
        "ctl_save_as", NULL,
        choices = c("As a new run" = "new", "In place of this one" = "replace")),
      shiny::conditionalPanel(
        "input.ctl_save_as == 'new'",
        shiny::textInput("ctl_name", "Name of the new run")),
      shiny::div(
        class = "d-flex flex-wrap gap-2",
        shiny::actionButton("ctl_save", "Save"),
        shiny::actionButton("ctl_save_launch", "Save and launch",
                            class = "btn-primary"))
    ),
    bslib::card(
      bslib::card_header("Changes made by nmpilot in the text above"),
      shiny::selectInput(
        "tr_type", "Change",
        choices = c("MU referencing (SAEM, IMP, BAYES)" = "mu",
                    "Inter-occasion variability" = "iov",
                    "M3 method for BQL data" = "m3")),
      shiny::conditionalPanel(
        "input.tr_type == 'iov'",
        .nmx_cols(shiny::textInput("tr_par", "Parameters (CL, V)"),
                  shiny::textInput("tr_occ", "Occasion column", "OCC"),
                  shiny::numericInput("tr_nocc", "Number of occasions", 2, min = 2))),
      shiny::conditionalPanel(
        "input.tr_type == 'm3'",
        .nmx_cols(shiny::textInput("tr_bql", "BQL flag column (0/1)", "BQL"),
                  shiny::numericInput("tr_lloq", "LLOQ (scale of DV)", NA))),
      shiny::div(shiny::actionButton("tr_go", "Apply to the text"))
    )
  )
}

.nmx_ui_analyses <- function() {
  bslib::nav_panel(
    "Analyses", value = "analyses",
    bslib::card(
      bslib::card_header("Launch an analysis of a finished run"),
      .nmx_cols(
        shiny::selectInput("an_run", "Run", choices = NULL),
        shiny::selectInput(
          "an_type", "Analysis",
          choices = stats::setNames(names(.nmx_job_labels), .nmx_job_labels)[-1]),
        shiny::numericInput("an_cores", "NONMEM runs at the same time",
                            nmpilot::nm_cores(verbose = FALSE)$auto, min = 1)),
      shiny::conditionalPanel(
        "input.an_type == 'vpc'",
        .nmx_cols(shiny::numericInput("vpc_nsim", "Number of simulations", 500, min = 20),
                  shiny::numericInput("vpc_seed", "Seed", 12345, min = 0))),
      shiny::conditionalPanel(
        "input.an_type == 'bootstrap'",
        .nmx_cols(shiny::numericInput("bs_n", "Number of replicates", 500, min = 2),
                  shiny::numericInput("bs_seed", "Seed", 12345, min = 0),
                  shiny::selectInput("bs_strata", "Stratified on", choices = c("None" = "")))),
      shiny::conditionalPanel(
        "input.an_type == 'jackknife'",
        shiny::p(class = "text-muted",
                 "One NONMEM run per subject, each without this subject.")),
      shiny::conditionalPanel(
        "input.an_type == 'profile'",
        shiny::selectInput("pr_param", "Parameter", choices = NULL),
        .nmx_cols(shiny::numericInput("pr_from", "First value", NA),
                  shiny::numericInput("pr_to", "Last value", NA),
                  shiny::numericInput("pr_by", "Step", NA))),
      shiny::conditionalPanel(
        "input.an_type == 'optimize'",
        shiny::p(class = "text-muted",
                 "Residual error, random effects and covariates, from the outputs of the run."),
        shiny::selectInput("op_cov", "Covariates", choices = NULL, multiple = TRUE),
        shiny::checkboxInput("op_level2",
                             "Also with a linearised model (one more NONMEM run)", FALSE)),
      shiny::div(shiny::actionButton("an_go", "Launch", class = "btn-primary"))
    )
  )
}

.nmx_ui_jobs <- function() {
  bslib::nav_panel(
    "Jobs", value = "jobs",
    bslib::card(
      bslib::card_header("Everything launched in this project"),
      shiny::p(class = "text-muted small", "Tap a row to see the job."),
      DT::DTOutput("jobs_table", fill = FALSE)
    ),
    bslib::card(
      bslib::card_header(shiny::textOutput("job_title", inline = TRUE)),
      shiny::uiOutput("job_result"),
      shiny::h6("Messages"),
      shiny::verbatimTextOutput("job_log", placeholder = TRUE)
    )
  )
}

.nmx_ui_covariates <- function() {
  bslib::nav_panel(
    "Covariates", value = "covariates",
    shiny::selectInput("ebe_run", "Run", choices = NULL),
    shiny::uiOutput("ebe_message"),
    bslib::card(
      bslib::card_header("Individual estimates (EBE) against a covariate"),
      .nmx_cols(shiny::selectInput("ebe_cov", "Covariate", choices = NULL),
                shiny::selectInput("ebe_eta", "ETA", choices = NULL, multiple = TRUE)),
      shiny::uiOutput("ebe_note"),
      shiny::plotOutput("ebe_plot", height = "480px")
    ),
    bslib::card(
      bslib::card_header("Screening of all the ETAs and covariates"),
      shiny::p(class = "text-muted small",
               "Tests of nm_optimize_base(); p_adj: Bonferroni. Tap a row to see its plot."),
      shiny::div(shiny::actionButton("scr_go", "Compute")),
      DT::DTOutput("scr_table", fill = FALSE)
    ),
    bslib::card(
      bslib::card_header("Wasserstein test"),
      .nmx_cols(shiny::selectInput("wa_eta", "ETA", choices = NULL),
                shiny::selectInput("wa_ref", "Reference run", choices = NULL),
                shiny::numericInput("wa_perm", "Permutations", 10000, min = 100)),
      shiny::p(class = "text-muted small",
               "For the covariate chosen above: lowest against highest quartile, or categories."),
      shiny::div(shiny::actionButton("wa_go", "Compute")),
      shiny::plotOutput("wa_plot", height = "420px"),
      DT::DTOutput("wa_table", fill = FALSE)
    )
  )
}

.nmx_ui_data <- function() {
  bslib::nav_panel(
    "Data", value = "data",
    shiny::selectInput("data_run", "Data set of the run", choices = NULL),
    shiny::uiOutput("data_dv_ui"),
    shiny::uiOutput("data_info"),
    bslib::card(bslib::card_header("Summary"),
                DT::DTOutput("data_summary", fill = FALSE)),
    bslib::card(bslib::card_header("Check of the data set for NONMEM"),
                DT::DTOutput("data_check", fill = FALSE)),
    bslib::card(
      bslib::card_header("Concentrations"),
      .nmx_cols(
        shiny::selectInput("data_time", "Time",
                           choices = c("TIME", "Time after dose" = "TAD")),
        shiny::selectInput("data_scale", "Scale", choices = c("linear", "log", "both")),
        shiny::selectInput("data_strat", "By", choices = c("None" = ""))),
      shiny::plotOutput("data_plot", height = "450px")
    )
  )
}
