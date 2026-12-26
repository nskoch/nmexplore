# Server of the Jobs, Edit, Analyses, Covariates and Data views. Each function
# receives `ctx`, the objects shared by the views (project, read_project, runs,
# jobs), and returns its own reactives, used by the other views and the tests.

# Value of an expression or, when it fails, an "nmx_error" with its message.
.nmx_quietly <- function(expr) {
  tryCatch(suppressMessages(suppressWarnings(expr)), error = function(e) {
    structure(list(message = conditionMessage(e)), class = "nmx_error")
  })
}

.nmx_ok <- function(x) !inherits(x, "nmx_error")

# In a render function: shows the message instead of the output.
.nmx_show_error <- function(x) {
  if (!.nmx_ok(x)) shiny::validate(shiny::need(FALSE, x$message))
}

.nmx_notify <- function(text, type = "error") {
  shiny::showNotification(text, type = type, duration = if (type == "error") 12 else 6)
}

.nmx_plain_table <- function(df, selection = "none") {
  DT::datatable(df, rownames = FALSE, selection = selection,
                options = list(dom = "t", pageLength = 500, scrollX = TRUE))
}

# Keeps the selection of a list when it is still one of the choices.
.nmx_update_choice <- function(session, input, id, choices, default = NULL) {
  sel <- shiny::isolate(input[[id]])
  sel <- sel[sel %in% choices]
  if (!length(sel)) sel <- if (is.null(default)) unname(choices)[1] else default
  shiny::updateSelectInput(session, id, choices = choices, selected = sel)
}

# Launcher given in the side bar, checked.
.nmx_nmfe <- function(input) {
  f <- trimws(input$nmfe %||% "")
  if (!nzchar(f)) {
    stop("Give the path of the NONMEM launcher (nmfe) in the Project panel.", call. = FALSE)
  }
  if (!file.exists(f) || dir.exists(f)) {
    stop("NONMEM launcher not found: ", f, call. = FALSE)
  }
  normalizePath(f, winslash = "/")
}

# ---- Jobs ------------------------------------------------------------------
.nmx_server_jobs <- function(input, output, session, ctx) {
  started <- shiny::reactiveVal(0)
  last <- shiny::reactiveVal(NULL)

  table <- shiny::reactivePoll(
    3000, session,
    # what is read on disk changes when a job starts, writes a message or ends
    checkFunc = function() {
      d <- .nmx_work_dir(ctx$project()$dir, "jobs")
      f <- list.files(d, full.names = TRUE, recursive = TRUE)
      i <- file.info(f)
      run <- !file.exists(file.path(unique(dirname(f)), "end.rds"))
      # while a job runs: its duration, and whether its process is alive
      paste(started(), d, paste(f, i$size, as.numeric(i$mtime), collapse = "|"),
            if (any(run)) floor(as.numeric(Sys.time()) / 15))
    },
    valueFunc = function() .nmx_jobs(ctx$project()$dir))

  # a job has ended: tell it, and read the project again
  shiny::observe({
    t <- table()
    old <- shiny::isolate(last())
    now <- stats::setNames(t$state, t$folder)
    last(now)
    was <- names(old)[old == "running"]
    ended <- t[t$folder %in% was & t$state != "running", , drop = FALSE]
    if (!nrow(ended)) return()
    for (i in seq_len(nrow(ended))) {
      .nmx_notify(paste0(.nmx_job_labels[[ended$type[i]]], " of ", ended$run[i], ": ",
                         ended$state[i], ". ", ended$note[i]),
                  if (ended$state[i] == "done") "message" else "error")
    }
    if (any(ended$type == "run")) shiny::isolate(ctx$read_project(force = TRUE))
  })

  output$jobs_table <- DT::renderDT({
    t <- table()
    shiny::validate(shiny::need(nrow(t) > 0L, "Nothing was launched from the application."))
    DT::datatable(
      data.frame(Job = unname(.nmx_job_labels[t$type]), Run = t$run, State = t$state,
                 Started = t$started, Minutes = t$minutes, Result = t$note),
      rownames = FALSE, selection = "single",
      options = list(dom = "tp", pageLength = 10, scrollX = TRUE, ordering = FALSE))
  })

  # the job shown stays the same when the table is drawn again
  shown <- shiny::reactiveVal(NULL)
  shiny::observeEvent(input$jobs_table_rows_selected, {
    shown(table()$folder[input$jobs_table_rows_selected])
  })
  job <- shiny::reactive({
    t <- table()
    if (!nrow(t)) return(NULL)
    i <- match(shown() %||% "", t$folder)
    t[if (is.na(i)) 1L else i, ]
  })

  output$job_title <- shiny::renderText({
    j <- job()
    if (is.null(j)) return("Job")
    paste0(.nmx_job_labels[[j$type]], " of ", j$run, ", ", j$started, ": ", j$state)
  })

  output$job_log <- shiny::renderText({
    j <- job()
    shiny::req(j)
    x <- c(.nmx_tail(file.path(j$folder, "messages.txt")),
           .nmx_tail(file.path(j$folder, "out.txt"), 100L))
    paste(x, collapse = "\n")
  })

  # state and folder only: the result is not drawn again at each message
  finished <- shiny::reactive({
    j <- job()
    if (is.null(j) || j$state != "done") return(NULL)
    list(type = j$type, folder = j$folder)
  })
  result <- shiny::reactiveVal(NULL)
  shiny::observe({
    f <- finished()
    if (is.null(f)) return(result(NULL))
    if (identical(shiny::isolate(result())$folder, f$folder)) return()
    v <- .nmx_quietly(readRDS(file.path(f$folder, "result.rds")))
    result(c(f, list(value = v)))
  })

  plots <- list(
    bootstrap = c("Confidence intervals" = "ci", "Distributions" = "dist"),
    jackknife = c("Influence by subject" = "bar", "Ranking" = "rank",
                  "Influence and parameters" = "scatter"),
    profile = c("OFV" = "ofv", "Change of OFV" = "dofv"),
    optimize = c("All" = "all", "Residual error" = "residual",
                 "Random effects" = "random", "Covariates" = "covariate"))

  output$job_result <- shiny::renderUI({
    r <- result()
    if (is.null(r) || !.nmx_ok(r$value)) return(NULL)
    if (r$type == "run") return(shiny::actionButton("job_open", "Open the run"))
    if (r$type == "vpc") return(shiny::actionButton("job_vpc", "Open the VPC view"))
    shiny::tagList(
      shiny::selectInput("job_plot_type", "Plot", choices = plots[[r$type]]),
      shiny::plotOutput("job_plot", height = "460px"),
      shiny::verbatimTextOutput("job_text"))
  })

  output$job_plot <- shiny::renderPlot({
    r <- result()
    shiny::req(r, input$job_plot_type %in% plots[[r$type]])
    p <- .nmx_quietly(graphics::plot(r$value, type = input$job_plot_type))
    .nmx_show_error(p)
    p
  })

  output$job_text <- shiny::renderText({
    r <- result()
    shiny::req(r)
    old <- options(width = 140)
    on.exit(options(old))
    paste(utils::capture.output(print(r$value)), collapse = "\n")
  })

  shiny::observeEvent(input$job_open, {
    shiny::updateSelectInput(session, "run", selected = job()$run)
    bslib::nav_select("view", "run", session = session)
  })
  shiny::observeEvent(input$job_vpc, {
    j <- job()
    v <- .nmx_vpc_ready(ctx$project()$dir, ctx$runs(), table())
    hit <- v[basename(dirname(v)) == paste0(j$run, "_", j$id)]
    if (length(hit)) shiny::updateSelectInput(session, "vpc_run", selected = hit[[1]])
    bslib::nav_select("view", "vpc", session = session)
  })

  list(
    table = table, job = job, result = result,
    # starts a job unless the same one is running, then shows it
    start = function(type, run, launch) {
      t <- .nmx_jobs(ctx$project()$dir)
      busy <- t$state == "running" & t$type == type & tolower(t$run) == tolower(run)
      x <- if (any(busy)) {
        structure(list(message = paste0(.nmx_job_labels[[type]], " of ", run,
                                        " is already running.")), class = "nmx_error")
      } else .nmx_quietly(launch())
      if (!.nmx_ok(x)) {
        .nmx_notify(x$message)
        return(invisible(NULL))
      }
      shown(NULL)
      started(started() + 1)
      bslib::nav_select("view", "jobs", session = session)
      invisible(x)
    })
}

# ---- Edit ------------------------------------------------------------------
.nmx_server_edit <- function(input, output, session, ctx) {
  written <- shiny::reactiveVal(0)
  check <- shiny::reactiveVal("")

  files <- shiny::reactive({
    written()
    .nmx_ctl_files(ctx$project()$dir, ctx$runs())
  })
  shiny::observe(.nmx_update_choice(session, input, "ctl_run", files()$run))

  file <- shiny::reactive({
    f <- files()
    f[match(input$ctl_run %||% "", f$run), ]
  })
  on_disk <- shiny::reactive({
    f <- file()
    shiny::req(!is.na(f$run), file.exists(f$read))
    .nmx_read_text(f$read)
  })

  # The text is loaded when another run is chosen, not when the project is read
  # again: what is being typed is never lost.
  load <- function() {
    x <- on_disk()
    shiny::updateTextAreaInput(session, "ctl_text", value = as.character(x))
    shiny::updateTextInput(session, "ctl_name",
                           value = .nmx_next_name(file()$run, files()))
    check("")
  }
  shiny::observeEvent(list(input$ctl_run, ctx$project()$dir), {
    if (!is.na(file()$run)) load()
  })
  shiny::observeEvent(input$ctl_reload, load())

  changed <- shiny::reactive(!.nmx_same_text(input$ctl_text %||% "", on_disk()))

  output$ctl_info <- shiny::renderUI({
    f <- file()
    shiny::req(!is.na(f$run))
    shiny::tagList(
      shiny::div(class = "text-muted small", f$read),
      if (is.na(f$run_dir)) shiny::div(class = "small", "Never run."),
      if (changed()) shiny::div(class = "text-danger small", "Changes not saved."))
  })

  shiny::observeEvent(input$ctl_check, {
    k <- .nmx_quietly(nmpilot::nm_ctl_check(.nmx_lines(input$ctl_text)))
    check(if (!.nmx_ok(k)) k$message else paste(c(
      sprintf("[%s] %s - %s", k$level, k$category, k$message),
      "", "Changes from the saved file:",
      .nmx_diff(on_disk(), input$ctl_text)), collapse = "\n"))
  })
  output$ctl_check_out <- shiny::renderText(check())

  shiny::observeEvent(input$tr_go, {
    x <- .nmx_lines(input$ctl_text)
    y <- .nmx_quietly(switch(input$tr_type,
      mu = nmpilot::nm_ctl_mu(x, verbose = FALSE),
      iov = nmpilot::nm_ctl_iov(
        x, parameters = strsplit(trimws(input$tr_par), "[, ;]+")[[1]],
        n_occ = .nmx_int(input$tr_nocc, "Number of occasions", 2L),
        occ = trimws(input$tr_occ), verbose = FALSE),
      m3 = {
        l <- suppressWarnings(as.numeric(input$tr_lloq))
        if (length(l) != 1L || is.na(l) || l <= 0) stop("Give the LLOQ.")
        nmpilot::nm_ctl_m3(x, bql = trimws(input$tr_bql), lloq = l, verbose = FALSE)
      }))
    if (!.nmx_ok(y)) return(.nmx_notify(y$message))
    y <- paste(as.character(y), collapse = "\n")
    if (.nmx_same_text(y, x)) return(.nmx_notify("Nothing to change.", "warning"))
    shiny::updateTextAreaInput(session, "ctl_text", value = y)
    check(paste(c("Changes made in the text (not saved):",
                  .nmx_diff(paste(x, collapse = "\n"), y)), collapse = "\n"))
  })

  # --- save ---
  pending <- shiny::reactiveVal(NULL)     # what the confirmation is about
  ask <- function(what, title, ...) {
    pending(what)
    shiny::showModal(shiny::modalDialog(
      ..., title = title, easyClose = TRUE,
      footer = shiny::tagList(
        shiny::modalButton("Cancel"),
        shiny::actionButton("ctl_confirm", "Continue", class = "btn-primary"))))
  }

  launch <- function(f) {
    ctx$jobs$start("run", f$run, function() {
      nmfe <- .nmx_nmfe(input)
      # results of a Wings run whose control stream is only in its folder
      if (!file.exists(f$write)) .nmx_write_text(.nmx_read_text(f$read), f$write)
      # two runs in one folder would share the work files of NM-TRAN
      if (!nzchar(f$subdir)) {
        t <- .nmx_jobs(ctx$project()$dir)
        for (j in t$folder[t$state == "running"]) {
          w <- readRDS(file.path(j, "spec.rds"))$where
          if (!is.null(w) && normalizePath(w, mustWork = FALSE) ==
              normalizePath(dirname(f$write))) {
            stop("Another run is going on in the same folder.", call. = FALSE)
          }
        }
      }
      .nmx_launch_run(ctx$project()$dir, f, nmfe)
    })
  }

  save <- function(then_launch) {
    f <- file()
    if (is.na(f$run)) return()
    if (!nzchar(trimws(input$ctl_text %||% ""))) return(.nmx_notify("The text is empty."))
    if (then_launch) {
      n <- .nmx_quietly(.nmx_nmfe(input))
      if (!.nmx_ok(n)) return(.nmx_notify(n$message))
    }
    if (identical(input$ctl_save_as, "replace")) {
      return(ask(list(action = "replace", launch = then_launch, file = f,
                      text = input$ctl_text), "Replace the control stream?",
                 shiny::p("File replaced: ", f$write),
                 shiny::p("The former text is kept in the folder _nmexplore/backup."),
                 if (then_launch && !is.na(f$run_dir)) {
                   shiny::p("The results of ", f$run, " will be replaced: ", f$run_dir)
                 }))
    }
    name <- trimws(input$ctl_name %||% "")
    folder <- dirname(f$write)
    # a run in its own folder (run2/run2.ctl): the new one goes beside it
    if (!nzchar(f$subdir) && !is.na(f$run_dir) &&
        normalizePath(folder) != normalizePath(ctx$project()$dir)) folder <- dirname(folder)
    bad <- .nmx_check_name(name, folder, files())
    if (!is.null(bad)) return(.nmx_notify(bad))
    to <- file.path(folder, paste0(name, ".ctl"))
    text <- .nmx_set_parent(input$ctl_text, f$run)
    # $DATA: a relative path may be wrong from the new folder
    x <- .nmx_quietly(.nmx_new_run_text(text, f, folder))
    if (!.nmx_ok(x)) return(.nmx_notify(x$message))
    w <- .nmx_quietly(.nmx_write_text(x, to, attr(on_disk(), "encoding")))
    if (!.nmx_ok(w)) return(.nmx_notify(w$message))
    .nmx_notify(paste0(name, " saved: ", to), "message")
    written(written() + 1)
    all <- files()
    shiny::updateSelectInput(session, "ctl_run", choices = all$run, selected = name)
    if (then_launch) launch(all[match(name, all$run), ])
  }
  shiny::observeEvent(input$ctl_save, save(FALSE))
  shiny::observeEvent(input$ctl_save_launch, save(TRUE))

  # --- launch the file as it is saved ---
  shiny::observeEvent(input$ctl_launch, {
    f <- file()
    if (is.na(f$run)) return()
    if (changed()) return(.nmx_notify("The text was changed: save it first."))
    n <- .nmx_quietly(.nmx_nmfe(input))
    if (!.nmx_ok(n)) return(.nmx_notify(n$message))
    if (is.na(f$run_dir)) return(launch(f))
    ask(list(action = "launch", launch = TRUE, file = f), "Launch this run again?",
        shiny::p("The results of ", f$run, " will be replaced: ", f$run_dir))
  })

  shiny::observeEvent(input$ctl_confirm, {
    p <- pending()
    pending(NULL)
    shiny::removeModal()
    if (is.null(p)) return()
    f <- p$file
    if (p$action == "replace") {
      x <- .nmx_quietly({
        if (file.exists(f$write)) .nmx_backup(f$write, ctx$project()$dir)
        .nmx_write_text(p$text, f$write, attr(on_disk(), "encoding"))
      })
      if (!.nmx_ok(x)) return(.nmx_notify(x$message))
      written(written() + 1)
      .nmx_notify(paste0("Saved: ", f$write), "message")
    }
    if (p$launch) launch(f)
  })

  list(files = files, file = file, changed = changed, check = check)
}

# Text of a new run. A relative path in $DATA is kept when nm_run() will find
# the file from the new folder (data.csv) or from the new run folder
# (../data.csv); otherwise the full path is written.
.nmx_new_run_text <- function(text, f, folder) {
  x <- .nmx_lines(text)
  tok <- .nmx_data_token(x)
  if (is.na(tok) || .nmx_is_full_path(tok)) return(text)
  if (file.exists(file.path(folder, tok)) ||
      startsWith(tok, "../") && file.exists(file.path(folder, substring(tok, 4L)))) {
    return(text)
  }
  old <- .nmx_find_data(tok, c(dirname(f$read), if (!is.na(f$run_dir)) f$run_dir))
  if (!file.exists(old)) return(text)
  paste(.nmx_set_data(x, old), collapse = "\n")
}

# ---- Analyses --------------------------------------------------------------
.nmx_server_analyses <- function(input, output, session, ctx) {
  shiny::observe({
    r <- ctx$runs()
    shiny::req(r, input$an_run %in% r$runs$run)
    ctl <- .nmx_ctl_as_run(r, input$an_run)
    shiny::req(!is.na(ctl))
    col <- .nmx_input(ctl)
    shiny::updateSelectInput(session, "bs_strata",
                             choices = c("None" = "", setdiff(col, c("DROP", "ID"))))
    cov <- .nmx_quietly(.nmx_covariates(.nmx_run_data(r, input$an_run), ctl))
    shiny::updateSelectInput(session, "op_cov",
                             choices = if (.nmx_ok(cov)) setdiff(names(cov), "ID") else character())
    p <- r$params[r$params$run == input$an_run & r$params$type == "THETA" &
                    !r$params$fixed, , drop = FALSE]
    shiny::updateSelectInput(session, "pr_param", choices = stats::setNames(
      p$index, sprintf("THETA(%s) %s = %s", p$index, p$name, signif(p$value, 4))))
  })

  shiny::observeEvent(input$an_go, {
    r <- ctx$runs()
    if (is.null(r) || !input$an_run %in% r$runs$run) return()
    type <- input$an_type
    opt <- c(list(n_cores = input$an_cores), switch(type,
      vpc = list(n_sim = input$vpc_nsim, seed = input$vpc_seed),
      bootstrap = list(n = input$bs_n, seed = input$bs_seed, strata = input$bs_strata),
      profile = list(param = as.integer(input$pr_param), from = input$pr_from,
                     to = input$pr_to, by = input$pr_by),
      optimize = list(covariates = input$op_cov, level2 = input$op_level2)))
    ctx$jobs$start(type, input$an_run, function() {
      # the proposals of level 1 do not use NONMEM
      no_nm <- type == "optimize" && !isTRUE(input$op_level2)
      .nmx_launch_analysis(ctx$project()$dir, r, input$an_run, type,
                           if (no_nm) NULL else .nmx_nmfe(input), opt)
    })
  })
  invisible(NULL)
}

# ---- Covariates ------------------------------------------------------------
.nmx_server_covariates <- function(input, output, session, ctx) {
  ebe <- shiny::reactive({
    r <- ctx$runs()
    shiny::req(r, input$ebe_run %in% r$runs$run)
    run <- input$ebe_run
    .nmx_quietly({
      d <- .nmx_run_dir(r, run)
      ctl <- .nmx_ctl_as_run(r, run)
      if (is.na(ctl)) stop("No control stream found.")
      e <- .nmx_ebe(d, run)
      etas <- setdiff(names(e), "ID")
      data <- .nmx_run_data(r, run)
      cov <- .nmx_covariates(data, ctl)
      if (ncol(cov) < 2L) stop("No covariate in the data file: ", data)
      if (!any(cov$ID %in% e$ID)) stop("The ID of the data file are not those of the run.")
      p <- r$params[r$params$run == run & r$params$type == "ETA_SD", , drop = FALSE]
      list(run = run, dir = d, ctl = ctl, data = data, ebe = e, cov = cov, etas = etas,
           labels = .nmx_eta_labels(ctl, etas),
           shrink = stats::setNames(p$shrinkage[match(etas, sprintf("ETA(%s)", p$index))],
                                    etas))
    })
  })

  output$ebe_message <- shiny::renderUI({
    e <- ebe()
    if (!.nmx_ok(e)) shiny::div(class = "text-danger", e$message)
  })

  shiny::observe({
    e <- ebe()
    none <- !.nmx_ok(e)
    cov <- if (none) character() else setdiff(names(e$cov), "ID")
    eta <- if (none) character() else {
      stats::setNames(e$etas, trimws(paste(e$etas, e$labels[e$etas])))
    }
    .nmx_update_choice(session, input, "ebe_cov", cov)
    .nmx_update_choice(session, input, "ebe_eta", eta, default = unname(eta))
    .nmx_update_choice(session, input, "wa_eta", eta)
  })

  ebe_plot <- shiny::reactive({
    e <- ebe()
    shiny::req(.nmx_ok(e), input$ebe_cov %in% names(e$cov))
    k <- intersect(input$ebe_eta, e$etas)
    if (!length(k)) k <- e$etas
    .nmx_quietly(.nmx_plot_ebe(e$ebe[c("ID", k)], e$cov, input$ebe_cov, e$labels, e$shrink))
  })
  output$ebe_plot <- shiny::renderPlot({
    p <- ebe_plot()
    .nmx_show_error(p)
    p
  })

  output$ebe_note <- shiny::renderUI({
    e <- ebe()
    shiny::req(.nmx_ok(e))
    k <- if (length(input$ebe_eta)) intersect(input$ebe_eta, e$etas) else e$etas
    high <- k[!is.na(e$shrink[k]) & e$shrink[k] > 30]
    shiny::tagList(
      if (isTRUE(input$ebe_cov %in% attr(e$cov, "varying"))) shiny::div(
        class = "small", input$ebe_cov,
        " changes within subjects: the value of the first record is used."),
      if (length(high)) shiny::div(
        class = "text-danger small", "Shrinkage above 30 % for ", paste(high, collapse = ", "),
        ": the EBE can hide or create a relationship with a covariate."))
  })

  # --- screening by nm_optimize_base(), level 1 ---
  screening <- shiny::reactiveVal(NULL)
  shiny::observeEvent(list(input$ebe_run, ctx$project()), screening(NULL))
  shiny::observeEvent(input$scr_go, {
    e <- ebe()
    if (!.nmx_ok(e)) return()
    shiny::withProgress(message = "Screening...", {
      x <- .nmx_quietly(nmpilot::nm_optimize_base(
        e$dir, covariates = setdiff(names(e$cov), "ID"), data = as.data.frame(e$cov),
        level = 1L, verbose = FALSE)$level1$covariates)
    })
    if (is.null(x)) x <- structure(list(message = "No result."), class = "nmx_error")
    screening(x)
  })
  output$scr_table <- DT::renderDT({
    x <- screening()
    shiny::req(x)
    .nmx_show_error(x)
    num <- vapply(x, is.numeric, NA)
    x[num] <- lapply(x[num], signif, 3)
    DT::datatable(x, rownames = FALSE, selection = "single",
                  options = list(dom = "tp", pageLength = 15, scrollX = TRUE))
  })
  shiny::observeEvent(input$scr_table_rows_selected, {
    x <- screening()[input$scr_table_rows_selected, ]
    shiny::updateSelectInput(session, "ebe_cov", selected = x$covariate)
    shiny::updateSelectInput(session, "ebe_eta",
                             selected = sub("^ETA\\(?([0-9]+)\\)?.*$", "ETA(\\1)", x$eta))
  })

  # --- Wasserstein ---
  wasserstein <- shiny::reactiveVal(NULL)
  shiny::observeEvent(list(input$ebe_run, ctx$project()), wasserstein(NULL))
  shiny::observeEvent(input$wa_go, {
    e <- ebe()
    r <- ctx$runs()
    if (!.nmx_ok(e) || !input$wa_eta %in% e$etas || !input$ebe_cov %in% names(e$cov)) return()
    runs <- stats::setNames(e$dir, e$run)
    ref <- input$wa_ref %||% ""
    if (nzchar(ref) && ref != e$run) {
      runs <- c(stats::setNames(.nmx_run_dir(r, ref), ref), runs)
    }
    # with two runs the ETA is found by its parameter: its number can differ
    lab <- e$labels[[input$wa_eta]]
    eta <- if (length(runs) > 1L && nzchar(lab)) lab else input$wa_eta
    shiny::withProgress(message = "Permutations...", {
      wasserstein(.nmx_quietly(nmpilot::nm_wasserstein(
        runs, covariates = input$ebe_cov, eta = eta, data = as.data.frame(e$cov),
        n_perm = .nmx_int(input$wa_perm, "Permutations", 100L))))
    })
  })
  output$wa_plot <- shiny::renderPlot({
    w <- wasserstein()
    shiny::req(w)
    .nmx_show_error(w)
    graphics::plot(w)
  })
  output$wa_table <- DT::renderDT({
    w <- wasserstein()
    shiny::req(w, .nmx_ok(w))
    t <- merge(w$tests, w$r2w[c("run", "eta", "R2W", "shrinkage_pct")], by = "run", sort = FALSE)
    num <- vapply(t, is.numeric, NA)
    t[num] <- lapply(t[num], signif, 3)
    .nmx_plain_table(t)
  })

  list(ebe = ebe, plot = ebe_plot, screening = screening, wasserstein = wasserstein)
}

# ---- Data ------------------------------------------------------------------
.nmx_server_data <- function(input, output, session, ctx) {
  # computed only when the view is open: a data set can be large
  data <- shiny::reactive({
    shiny::req(input$view == "data")
    r <- ctx$runs()
    shiny::req(r, input$data_run %in% r$runs$run)
    f <- .nmx_run_data(r, input$data_run)
    .nmx_quietly({
      if (is.na(f) || !file.exists(f)) stop("Data file not found: ", f)
      dv <- .nmx_dv_column(f, .nmx_ctl_as_run(r, input$data_run))
      use <- if (isTRUE(input$data_dv %in% dv$choices)) input$data_dv else dv$default
      # without `dv_col`, nm_read_csv() can ask for the column in the R console,
      # which would block the application
      list(file = f, dv = dv, use = use,
           data = nmpilot::nm_read_csv(f, dv_col = if (use != "DV") use,
                                       verbose = FALSE)$data)
    })
  })

  # shown only when there is a choice
  output$data_dv_ui <- shiny::renderUI({
    d <- data()
    shiny::req(.nmx_ok(d), length(d$dv$choices) > 1L)
    shiny::selectInput("data_dv", "DV column", choices = d$dv$choices, selected = d$use)
  })

  output$data_info <- shiny::renderUI({
    d <- data()
    if (!.nmx_ok(d)) return(shiny::div(class = "text-danger", d$message))
    shiny::div(class = "text-muted small", d$file,
               " (whole file: the IGNORE and ACCEPT conditions of $DATA are not applied)")
  })

  shiny::observe({
    d <- data()
    shiny::req(.nmx_ok(d))
    v <- setdiff(names(d$data), c(.nmx_not_cov, "DV_norm"))
    v <- v[vapply(v, function(x) {
      length(unique(d$data[[x]][!is.na(d$data[[x]])])) %in% 2:8
    }, NA)]
    .nmx_update_choice(session, input, "data_strat", c("None" = "", v))
  })

  output$data_summary <- DT::renderDT({
    d <- data()
    shiny::req(.nmx_ok(d))
    s <- .nmx_quietly(nmpilot::nm_summary(d$data, verbose = FALSE))
    .nmx_show_error(s)
    .nmx_plain_table(s)
  })

  check <- shiny::reactive({
    d <- data()
    shiny::req(.nmx_ok(d))
    .nmx_quietly(nmpilot::nm_check_dataset(
      d$file, cols = if (d$use != "DV") c(DV = d$use), verbose = FALSE))
  })
  output$data_check <- DT::renderDT({
    k <- check()
    .nmx_show_error(k)
    f <- k$findings
    shiny::validate(shiny::need(NROW(f) > 0L, "No problem found."))
    f$rows <- vapply(f$rows, function(x) {
      paste0(paste(utils::head(x, 20), collapse = ", "), if (length(x) > 20) "...")
    }, "")
    .nmx_plain_table(f)
  })

  plot <- shiny::reactive({
    d <- data()
    shiny::req(.nmx_ok(d), input$data_scale, input$data_time)
    .nmx_quietly(nmpilot::nm_plot_dv(
      d$data, time_var = input$data_time, scales = input$data_scale,
      strat = if (nzchar(input$data_strat %||% "")) input$data_strat, verbose = FALSE))
  })
  output$data_plot <- shiny::renderPlot({
    p <- plot()
    .nmx_show_error(p)
    p
  })

  list(data = data, check = check, plot = plot)
}
