#' Server of the application
#'
#' @inheritParams nm_explore
#' @return A 'shiny' server function.
#' @keywords internal
#' @export
nmx_server <- function(dir = getwd()) {
  force(dir)

  function(input, output, session) {

    dt_options <- list(pageLength = 25, scrollX = TRUE, dom = "ftip")

    # ---- Project --------------------------------------------------------
    project <- shiny::reactiveVal(.nmx_scan(dir))

    read_project <- function(force = FALSE) {
      d <- trimws(input$dir %||% dir)
      old <- project()
      if (!force && identical(d, old$dir) &&
          identical(.nmx_signature(d), old$signature)) {
        return(invisible(FALSE))
      }
      project(.nmx_scan(d))
      invisible(TRUE)
    }

    shiny::observeEvent(input$scan, read_project(force = TRUE))

    shiny::observe({
      sec <- as.numeric(input$refresh %||% "0")
      if (is.na(sec) || sec <= 0) return()
      shiny::invalidateLater(sec * 1000)
      shiny::isolate(read_project(force = FALSE))
    })

    runs <- shiny::reactive(project()$runs)
    run_names <- shiny::reactive({
      r <- runs()
      if (is.null(r)) character(0) else r$runs$run
    })

    output$scan_info <- shiny::renderUI({
      p <- project()
      if (!is.null(p$error)) {
        return(shiny::div(class = "text-danger small", p$error))
      }
      shiny::div(class = "text-muted small",
                 sprintf("%d runs, read at %s", length(run_names()),
                         format(p$time, "%H:%M:%S")))
    })

    # Keep the run choices up to date.
    shiny::observe({
      rn <- run_names()
      sel <- shiny::isolate(input$run)
      if (is.null(sel) || !sel %in% rn) sel <- rn[1]
      shiny::updateSelectInput(session, "run", choices = rn, selected = sel)
      a <- shiny::isolate(input$cmp_a)
      b <- shiny::isolate(input$cmp_b)
      if (is.null(a) || !a %in% rn) a <- rn[min(2L, length(rn))]
      if (is.null(b) || !b %in% rn) b <- rn[1]
      shiny::updateSelectInput(session, "cmp_a", choices = rn, selected = a)
      shiny::updateSelectInput(session, "cmp_b", choices = rn, selected = b)
    })

    open_run <- function(run) {
      shiny::updateSelectInput(session, "run", selected = run)
      bslib::nav_select("view", "run", session = session)
    }

    # ---- Runs view ------------------------------------------------------
    runs_df <- shiny::reactive({
      r <- runs()
      if (is.null(r)) return(NULL)
      df <- .nmx_runs_table(r)
      df[df$Status %in% (input$status_filter %||% unique(df$Status)), ,
         drop = FALSE]
    })

    output$runs_table <- DT::renderDT({
      df <- runs_df()
      shiny::validate(shiny::need(!is.null(df), "No run to show."))
      DT::datatable(df, rownames = FALSE, selection = "single",
                    options = dt_options)
    })

    shiny::observeEvent(input$runs_table_rows_selected, {
      i <- input$runs_table_rows_selected
      df <- runs_df()
      if (length(i) == 1L && !is.null(df)) open_run(df$Run[i])
    })

    # ---- Run view -------------------------------------------------------
    output$run_summary <- DT::renderDT({
      shiny::req(runs(), input$run)
      s <- .nmx_run_summary(runs(), input$run)
      shiny::validate(shiny::need(!is.null(s), "Run not found."))
      DT::datatable(s, rownames = FALSE, colnames = c("", ""),
                    selection = "none",
                    options = list(dom = "t", pageLength = 50,
                                   ordering = FALSE, scrollX = TRUE))
    })

    output$run_params <- DT::renderDT({
      shiny::req(runs(), input$run)
      p <- .nmx_params(runs(), input$run)
      shiny::validate(shiny::need(!is.null(p), "No parameter estimates."))
      DT::datatable(p, rownames = FALSE, selection = "none",
                    options = list(dom = "t", pageLength = 100,
                                   scrollX = TRUE))
    })

    gof <- shiny::reactive({
      shiny::req(runs(), input$run)
      f <- .nmx_find_sdtab(.nmx_run_dir(runs(), input$run))
      if (is.na(f)) return(list(error = "No sdtab or .fit table for this run."))
      g <- tryCatch(suppressMessages(suppressWarnings(nmpilot::nm_gof(f))),
                    error = function(e) e)
      if (inherits(g, "error")) return(list(error = conditionMessage(g)))
      list(gof = g)
    })

    shiny::observe({
      g <- gof()
      types <- if (is.null(g$gof)) character(0) else names(g$gof$plots)
      sel <- shiny::isolate(input$gof_type)
      if (is.null(sel) || !sel %in% types) sel <- types[1]
      shiny::updateSelectInput(session, "gof_type", choices = types,
                               selected = sel)
    })

    output$gof_message <- shiny::renderUI({
      g <- gof()
      if (!is.null(g$error)) shiny::div(class = "text-muted", g$error)
    })

    output$gof_plot <- shiny::renderPlot({
      g <- gof()
      shiny::req(g$gof, input$gof_type)
      p <- g$gof$plots[[input$gof_type]]
      shiny::req(p)
      p
    })

    # ---- Compare view ---------------------------------------------------
    cmp <- shiny::eventReactive(input$cmp_go, {
      r <- runs()
      shiny::req(r, input$cmp_a, input$cmp_b)
      if (identical(input$cmp_a, input$cmp_b)) {
        return(list(error = "Choose two different runs."))
      }
      da <- .nmx_run_dir(r, input$cmp_a)
      db <- .nmx_run_dir(r, input$cmp_b)
      res <- shiny::withProgress(message = "Comparing the runs...", {
        tryCatch(suppressMessages(suppressWarnings(
          nmpilot::nm_compare(da, db,
                              labels = c(input$cmp_a, input$cmp_b)))),
          error = function(e) e)
      })
      if (inherits(res, "error")) return(list(error = conditionMessage(res)))
      list(cmp = res)
    })

    output$cmp_message <- shiny::renderUI({
      if (input$cmp_go == 0) {
        return(shiny::div(class = "text-muted",
                          "Choose two runs, then press Compare."))
      }
      x <- cmp()
      if (!is.null(x$error)) shiny::div(class = "text-danger", x$error)
    })

    output$cmp_metrics <- DT::renderDT({
      x <- cmp()
      shiny::req(x$cmp)
      m <- x$cmp$metrics
      num <- vapply(m, is.numeric, logical(1))
      m[num] <- lapply(m[num], signif, 4)
      DT::datatable(m, rownames = FALSE, selection = "none",
                    options = list(dom = "t", scrollX = TRUE))
    })

    output$cmp_tests <- DT::renderDT({
      x <- cmp()
      shiny::req(x$cmp)
      t <- x$cmp$tests$table
      shiny::req(t)
      t$statistic <- signif(t$statistic, 4)
      t$p <- signif(t$p, 3)
      DT::datatable(t, rownames = FALSE, selection = "none",
                    options = list(dom = "t", scrollX = TRUE))
    })

    output$cmp_plot <- shiny::renderPlot({
      x <- cmp()
      shiny::req(x$cmp, input$cmp_type)
      p <- tryCatch(suppressMessages(suppressWarnings(
        graphics::plot(x$cmp, type = input$cmp_type))),
        error = function(e) e)
      shiny::validate(shiny::need(!inherits(p, "error"),
                                  "This plot is not available for these runs."))
      p
    })

    # ---- Tree view ------------------------------------------------------
    tree <- shiny::reactive({
      r <- runs()
      shiny::req(r)
      tryCatch(suppressMessages(suppressWarnings(
        nmpilot::nm_model_diagram(r))), error = function(e) e)
    })

    output$tree_plot <- shiny::renderPlot({
      d <- tree()
      shiny::validate(shiny::need(!inherits(d, "error"),
                                  "The tree could not be drawn."))
      d$plot
    }, res = 110)

    shiny::observeEvent(input$tree_click, {
      d <- tree()
      if (inherits(d, "error")) return()
      hit <- shiny::nearPoints(d$tree, input$tree_click, xvar = "x",
                               yvar = "y", threshold = 30, maxpoints = 1)
      if (nrow(hit) == 1L) open_run(hit$run)
    })

    # ---- VPC view -------------------------------------------------------
    vpc_files <- shiny::reactive({
      p <- project()
      .nmx_find_vpc(p$dir)
    })

    shiny::observe({
      f <- vpc_files()
      p <- project()
      lab <- if (length(f)) sub(paste0("^", p$dir, "/?"), "", f) else f
      shiny::updateSelectInput(session, "vpc_file",
                               choices = stats::setNames(f, lab))
    })

    output$vpc_message <- shiny::renderUI({
      if (length(vpc_files()) == 0L) {
        shiny::div(class = "text-muted",
                   "No VPC image (png or jpeg file whose name contains 'vpc').")
      }
    })

    output$vpc_image <- shiny::renderImage({
      f <- input$vpc_file
      shiny::req(f, file.exists(f))
      list(src = f, alt = basename(f), style = "max-width: 100%; height: auto;")
    }, deleteFile = FALSE)
  }
}

`%||%` <- function(a, b) if (is.null(a)) b else a
