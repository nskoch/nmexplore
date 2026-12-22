#' User interface of the application
#'
#' @inheritParams nm_explore
#' @return A 'shiny' UI object.
#' @keywords internal
#' @export
nmx_ui <- function(dir = getwd()) {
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
    shiny::uiOutput("scan_info")
  )

  bslib::page_navbar(
    title = "nmexplore",
    id = "view",
    theme = bslib::bs_theme(version = 5),
    sidebar = project_sidebar,
    fillable = FALSE,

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
      )
    ),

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
        bslib::card_header("Visual predictive checks found in the project"),
        shiny::selectInput("vpc_file", "Image", choices = NULL,
                           width = "100%"),
        shiny::uiOutput("vpc_message"),
        shiny::imageOutput("vpc_image", height = "auto")
      )
    )
  )
}
