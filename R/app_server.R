#' Server of the application
#'
#' @inheritParams nm_explore
#' @param remote Is the application used from another device? Quit then always
#'   asks for a confirmation, as it cannot be started again from there.
#' @return A 'shiny' server function.
#' @keywords internal
#' @export
nmx_server <- function(dir = getwd(), remote = FALSE) {
  force(dir)
  force(remote)

  function(input, output, session) {

    dt_options <- list(pageLength = 25, dom = .nmx_dom("ftip"))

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

    output$nmfe_info <- shiny::renderUI({
      f <- trimws(input$nmfe %||% "")
      if (!nzchar(f)) {
        shiny::div(class = "text-muted small", "Needed only to launch NONMEM.")
      } else if (!file.exists(f)) {
        shiny::div(class = "text-danger small", "File not found.")
      }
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
      keep <- function(id, none = NULL) {
        sel <- shiny::isolate(input[[id]])
        if (is.null(sel) || !all(sel %in% c(rn, none))) sel <- c(none, rn)[1]
        shiny::updateSelectInput(session, id, choices = c(none, rn), selected = sel)
      }
      for (id in c("an_run", "ebe_run", "data_run")) keep(id)
      keep("wa_ref", c("None" = ""))
      shiny::updateSelectInput(session, "par_runs", choices = rn,
                               selected = intersect(shiny::isolate(input$par_runs), rn))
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
      # hidden on a phone; both are in the Run view
      wide <- which(names(df) %in% c("Description", "Parent")) - 1L
      DT::datatable(df, rownames = FALSE, selection = "single",
                    options = c(dt_options, list(columnDefs = list(
                      list(className = "nmx-wide", targets = as.list(wide))))))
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
                    options = list(dom = .nmx_dom("t"), pageLength = 50,
                                   ordering = FALSE))
    })

    output$run_params <- DT::renderDT({
      shiny::req(runs(), input$run)
      p <- .nmx_params(runs(), input$run)
      shiny::validate(shiny::need(!is.null(p), "No parameter estimates."))
      DT::datatable(p, rownames = FALSE, selection = "none",
                    options = list(dom = .nmx_dom("t"), pageLength = 100))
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

    run_ctl <- shiny::reactive({
      shiny::req(runs(), input$run)
      .nmx_ctl_as_run(runs(), input$run)
    })

    output$run_ctl_info <- shiny::renderUI({
      f <- run_ctl()
      if (is.na(f)) return(shiny::div(class = "text-muted", "No control stream found."))
      own <- if (.nmx_is_run_subdir(dirname(f))) .nmx_ctl_in(dirname(dirname(f)), input$run) else NA
      changed <- !is.na(own) && .nmx_changed_since(f, own)
      shiny::tagList(
        shiny::div(class = "text-muted small", f),
        if (changed) shiny::div(
          class = "text-warning-emphasis small",
          "This is the text of the run. The file of the project was changed since: ", own))
    })

    output$run_ctl <- shiny::renderText({
      f <- run_ctl()
      shiny::req(!is.na(f))
      as.character(.nmx_read_text(f))
    })

    shiny::observeEvent(input$run_edit, {
      shiny::updateSelectInput(session, "ctl_run", selected = input$run)
      bslib::nav_select("view", "edit", session = session)
    })

    output$run_roles <- DT::renderDT({
      f <- run_ctl()
      shiny::req(!is.na(f))
      m <- .nmx_quietly(nmpilot::nm_identify_parameters(f))
      .nmx_show_error(m)
      .nmx_plain_table(as.data.frame(m$parameter_table))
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
                    options = list(dom = .nmx_dom("t")))
    })

    output$cmp_tests <- DT::renderDT({
      x <- cmp()
      shiny::req(x$cmp)
      t <- x$cmp$tests$table
      shiny::req(t)
      t$statistic <- signif(t$statistic, 4)
      t$p <- signif(t$p, 3)
      DT::datatable(t, rownames = FALSE, selection = "none",
                    options = list(dom = .nmx_dom("t")))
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

    par_table <- shiny::reactive({
      r <- runs()
      shiny::req(r, input$par_what)
      shiny::validate(shiny::need(length(input$par_runs) > 0L, "Choose the runs."))
      # restricted in the $params table, which holds one row per parameter
      p <- r$params[r$params$run %in% input$par_runs, , drop = FALSE]
      f <- identical(input$par_what, "format")
      t <- .nmx_quietly(as.data.frame(nmpilot::nm_compare_runs(
        p, what = if (f) "value" else input$par_what, format = f)))
      .nmx_show_error(t)
      num <- vapply(t, is.numeric, NA)
      t[num] <- lapply(t[num], signif, 4)
      t[c(setdiff(names(t), input$par_runs), intersect(input$par_runs, names(t)))]
    })

    output$par_table <- DT::renderDT(.nmx_plain_table(par_table()))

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

    # ---- Edit, Analyses, Jobs, Covariates and Data views -----------------
    ctx <- list(project = project, read_project = read_project, runs = runs)
    jobs <- .nmx_server_jobs(input, output, session, ctx)
    ctx$jobs <- jobs
    edit <- .nmx_server_edit(input, output, session, ctx)
    analyses <- .nmx_server_analyses(input, output, session, ctx)
    covariates <- .nmx_server_covariates(input, output, session, ctx)
    data <- .nmx_server_data(input, output, session, ctx)

    # ---- Connection lost and found ----------------------------------------
    # The page reloads itself when the connection comes back (see www.R), except
    # when a text is not saved; it then gives back what was shown.
    shiny::observe({
      unsaved <- isTRUE(tryCatch(edit$changed(), error = function(e) FALSE)) &&
        nzchar(input$ctl_text %||% "")
      session$sendCustomMessage("nmx_unsaved", unsaved)
    })
    shiny::observeEvent(input$nmx_restore, {
      x <- input$nmx_restore
      if (is.character(x$dir) && nzchar(x$dir) && !identical(x$dir, project()$dir)) {
        shiny::updateTextInput(session, "dir", value = x$dir)
        project(.nmx_scan(x$dir))
      }
      if (isTRUE(x$run %in% run_names())) {
        shiny::updateSelectInput(session, "run", choices = run_names(), selected = x$run)
      }
      if (isTRUE(x$ctl_run %in% edit$files()$run)) {
        shiny::updateSelectInput(session, "ctl_run", choices = edit$files()$run,
                                 selected = x$ctl_run)
      }
      if (isTRUE(x$view %in% .nmx_views)) {
        bslib::nav_select("view", x$view, session = session)
      }
    }, once = TRUE)

    # ---- Quit ------------------------------------------------------------
    quit <- function() {
      session$sendCustomMessage(
        "nmx_quit", paste("nmexplore is closed. You can close this tab.",
                          "The runs that were launched go on."))
      # once the message has left
      session$onFlushed(function() shiny::stopApp())
    }
    shiny::observeEvent(input$quit, {
      unsaved <- isTRUE(tryCatch(edit$changed(), error = function(e) FALSE))
      if (!unsaved && !remote) return(quit())
      shiny::showModal(shiny::modalDialog(
        if (unsaved) shiny::p("The changes made in the Edit view are not saved."),
        if (remote) shiny::p("nmexplore stops on the computer: it can be started again only from there."),
        title = if (unsaved) "Quit without saving?" else "Stop nmexplore?",
        easyClose = TRUE,
        footer = shiny::tagList(
          shiny::modalButton("Cancel"),
          shiny::actionButton("quit_confirm", "Quit", class = "btn-danger"))))
    })
    shiny::observeEvent(input$quit_confirm, quit())

    # ---- VPC view -------------------------------------------------------
    vpc_ready <- shiny::reactive({
      .nmx_vpc_ready(project()$dir, runs(), jobs$table())
    })

    shiny::observe({
      v <- vpc_ready()
      sel <- shiny::isolate(input$vpc_run)
      if (is.null(sel) || !sel %in% v) sel <- if (length(v)) v[[1]]
      shiny::updateSelectInput(session, "vpc_run", choices = v, selected = sel)
    })

    output$vpc_sim_message <- shiny::renderUI({
      if (!length(vpc_ready())) {
        shiny::div(class = "text-muted",
                   "No simulation yet: launch a VPC in the Analyses view.")
      }
    })

    vpc <- shiny::reactive({
      shiny::req(input$vpc_run, input$vpc_run %in% vpc_ready())
      .nmx_quietly(nmpilot::nm_vpc(
        input$vpc_run, type = as.integer(input$vpc_type),
        bin_method = as.integer(input$vpc_bins),
        n_bins_quantile = max(2L, as.integer(input$vpc_nbins %||% 8), na.rm = TRUE),
        show_hist = FALSE,
        col_names = c("NSIM", "ID", "TIME", "AMT", "MDV", "DV", "PRED", "IPRED")))
    })

    output$vpc_plot <- shiny::renderPlot({
      p <- vpc()
      .nmx_show_error(p)
      p
    })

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
