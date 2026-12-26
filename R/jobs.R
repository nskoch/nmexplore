# Internal helpers: jobs. A job is one call to nmpilot that launches NONMEM (or
# takes time), made by a separate R process. Everything about it is in its
# folder <project>/_nmexplore/jobs/<id>, so that its state is read on disk.

.nmx_job_labels <- c(run = "Run", vpc = "VPC", bootstrap = "Bootstrap",
                     jackknife = "Jackknife", profile = "Likelihood profile",
                     optimize = "Improvement proposals")

# NONMEM launcher: option, then the usual installation folders.
.nmx_find_nmfe <- function() {
  o <- getOption("nmexplore.nmfe")
  if (!is.null(o)) return(o)
  pat <- if (.Platform$OS.type == "windows") {
    c("C:/nm7*/run/nmfe7*.bat", "D:/nm7*/run/nmfe7*.bat")
  } else {
    c("/opt/nm7*/run/nmfe7[0-9]", "/opt/NONMEM/nm7*/run/nmfe7[0-9]")
  }
  f <- Sys.glob(pat)
  if (length(f)) f[order(basename(f), decreasing = TRUE)][1] else ""
}

.nmx_new_id <- function() {
  x <- basename(tempfile(pattern = "x"))
  paste0(format(Sys.time(), "%Y%m%d_%H%M%S"), "_",
         substr(x, nchar(x) - 3L, nchar(x)))
}

# Writes the folder of a job and starts it. `steps`: list of list(fun, args),
# functions of nmpilot called one after the other; the value of the last one
# is the result.
.nmx_job_start <- function(dir, id, type, run, steps, info = list()) {
  job <- .nmx_work_dir(dir, "jobs", id)
  dir.create(job, recursive = TRUE, showWarnings = FALSE)
  spec <- c(list(id = id, type = type, run = run, steps = steps,
                 lib = .libPaths(), created = Sys.time()), info)
  saveRDS(spec, file.path(job, "spec.rds"))
  script <- system.file("job", "run_job.R", package = "nmexplore")
  rscript <- file.path(R.home("bin"),
                       if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
  # R CMD check sets R_TESTS, which makes a child R process fail
  rt <- Sys.getenv("R_TESTS", NA)
  Sys.unsetenv("R_TESTS")
  if (!is.na(rt)) on.exit(Sys.setenv(R_TESTS = rt), add = TRUE)
  system2(rscript, c("--vanilla", shQuote(script), shQuote(normalizePath(job))),
          wait = FALSE, stdout = file.path(job, "out.txt"),
          stderr = file.path(job, "messages.txt"))
  invisible(job)
}

# Is a process alive? NA when it cannot be known.
.nmx_pid_alive <- function(pid) {
  if (is.na(pid)) return(NA)
  if (.Platform$OS.type == "windows") {
    # tools::pskill() would kill the process: tasklist only lists it
    x <- tryCatch(suppressWarnings(
      system2("tasklist", c("/NH", "/FI", shQuote(paste("PID eq", pid), "cmd")),
              stdout = TRUE, stderr = FALSE)), error = function(e) NULL)
    if (is.null(x)) return(NA)
    return(any(grepl(paste0("\\b", pid, "\\b"), x) &
                 grepl("^\\s*R(script|term)", x, ignore.case = TRUE)))
  }
  isTRUE(tools::pskill(pid, 0L))
}

# State of a job: "running", "done", "failed" or "interrupted".
.nmx_job_state <- function(job, spec) {
  end <- file.path(job, "end.rds")
  read_end <- function() {
    e <- tryCatch(readRDS(end), error = function(e) NULL)
    if (is.null(e)) return(list(state = "running", end = NULL))
    list(state = if (isTRUE(e$ok)) "done" else "failed", end = e)
  }
  if (file.exists(end)) return(read_end())
  pf <- file.path(job, "pid.txt")
  pid <- if (file.exists(pf)) {
    suppressWarnings(as.integer(readLines(pf, n = 1L, warn = FALSE)))
  } else NA_integer_
  if (!length(pid)) pid <- NA_integer_
  age <- as.numeric(difftime(Sys.time(), spec$created, units = "secs"))
  alive <- .nmx_pid_alive(pid)
  # no process number after one minute: the R process never started
  dead <- if (is.na(pid)) age > 60 else isFALSE(alive)
  if (!dead) return(list(state = "running", end = NULL))
  # it may have ended between the two readings
  if (file.exists(end)) return(read_end())
  list(state = "interrupted", end = NULL)
}

# TRUE for each run of nm_run() that gave a new .lst with a final status. The
# .lst of a former run may still be there when NONMEM could not start.
.nmx_run_done <- function(value, created) {
  lst <- file.path(value$reg_dir, paste0(value$run, ".lst"))
  new <- file.mtime(lst) >= created - 2
  !is.na(value$minimization_status) & value$minimization_status != "nmtran_error" &
    new %in% TRUE
}

# One line about the result of a finished job.
.nmx_job_note <- function(type, value, end, created) {
  if (!is.null(end$error)) return(end$error)
  if (is.null(value)) return("")
  tryCatch(switch(type,
    run = , vpc = {
      ok <- .nmx_run_done(value, created)
      if (type == "vpc" && all(ok)) return("Simulations ready")
      paste(ifelse(ok, paste0(value$minimization_status,
                              ifelse(is.na(value$ofv), "",
                                     sprintf(", OFV %.3f", value$ofv))),
                   paste0(value$run, ": NONMEM gave no result, see the messages")),
            collapse = "; ")
    },
    bootstrap = sprintf("%d of %d replicates successful", value$n_successful,
                        value$n_run),
    jackknife = sprintf("%d of %d runs used", nrow(value$summary),
                        nrow(value$all_runs)),
    profile = sprintf("%d of %d runs converged",
                      sum(value$results$min_ok %in% TRUE), nrow(value$results)),
    optimize = if (is.null(value$level2)) "From the outputs of the run" else
      "With the linearised model",
    ""), error = function(e) "")
}

# Table of the jobs of a project, the most recent first.
.nmx_jobs <- function(dir) {
  d <- .nmx_work_dir(dir, "jobs")
  jobs <- list.files(d, full.names = TRUE)
  jobs <- rev(sort(jobs[file.exists(file.path(jobs, "spec.rds"))]))
  rows <- lapply(jobs, function(j) {
    spec <- tryCatch(readRDS(file.path(j, "spec.rds")), error = function(e) NULL)
    if (is.null(spec)) return(NULL)
    st <- .nmx_job_state(j, spec)
    last <- if (is.null(st$end)) {
      if (st$state == "running") Sys.time() else NA
    } else st$end$time
    note <- if (is.null(st$end)) {
      .nmx_tail(file.path(j, "messages.txt"), 1L)
    } else {
      v <- tryCatch(readRDS(file.path(j, "result.rds")), error = function(e) NULL)
      if (spec$type %in% c("run", "vpc") && !is.null(v) &&
          !all(.nmx_run_done(v, spec$created))) st$state <- "failed"
      .nmx_job_note(spec$type, v, st$end, spec$created)
    }
    data.frame(id = spec$id, type = spec$type, run = spec$run, state = st$state,
               started = format(spec$created, "%d/%m %H:%M"),
               minutes = round(as.numeric(difftime(last, spec$created,
                                                   units = "mins")), 1),
               note = if (length(note)) trimws(note) else "",
               folder = j, stringsAsFactors = FALSE)
  })
  rows <- do.call(rbind, rows)
  if (is.null(rows)) {
    rows <- data.frame(id = character(), type = character(), run = character(),
                       state = character(), started = character(),
                       minutes = numeric(), note = character(),
                       folder = character(), stringsAsFactors = FALSE)
  }
  rows
}

# Last lines of a text file (character(0) when there is none).
.nmx_tail <- function(file, n = 200L) {
  if (!file.exists(file)) return(character(0))
  x <- tryCatch(readLines(file, warn = FALSE), error = function(e) character(0))
  x <- utils::tail(x, n)
  bad <- !validUTF8(x)
  x[bad] <- iconv(x[bad], "latin1", "UTF-8")
  x
}

# Launch of a control stream as it is on disk. `f`: a row of .nmx_ctl_files().
.nmx_launch_run <- function(dir, f, nmfe) {
  flat <- !nzchar(f$subdir)
  steps <- list(list(fun = "nm_run", args = list(
    ctl = normalizePath(f$write, winslash = "/", mustWork = TRUE),
    nmfe_path = nmfe, analysis_dir = dirname(f$write), run_subdir = f$subdir,
    # the user asked for this run: it is made even if results exist
    skip_terminated = FALSE)))
  .nmx_job_start(dir, .nmx_new_id(), "run", f$run, steps,
                 list(where = if (flat) dirname(f$write) else
                   file.path(dirname(f$write), paste0(f$run, f$subdir))))
}

# Copy of a finished run in which a VPC can be made: nm_vpc_ctl() needs a line
# NSIM = in $PK, added here when the model has none. The run is not modified.
.nmx_vpc_copy <- function(runs, run, to) {
  ctl <- .nmx_ctl_as_run(runs, run)
  d <- .nmx_run_dir(runs, run)
  find <- function(ext) {
    f <- list.files(d, full.names = TRUE)
    f[tolower(basename(f)) == tolower(paste0(run, ext))][1]
  }
  ext <- find(".ext")
  lst <- find(".lst")
  if (is.na(ext) || is.na(lst)) stop("The .ext and .lst files of the run are needed.",
                                     call. = FALSE)
  x <- .nmx_lines(.nmx_read_text(ctl))
  pk <- grep("^\\s*\\$PK\\b", x, ignore.case = TRUE)
  if (!length(pk)) stop("nm_vpc_ctl() needs a $PK record: no VPC for this model.",
                        call. = FALSE)
  rec <- grep("^\\s*\\$[A-Za-z]", x)
  last <- c(rec[rec > pk[1]] - 1L, length(x))[1]
  if (!any(grepl("^\\s*NSIM\\s*=", x[pk[1]:last], ignore.case = TRUE))) {
    x <- append(x, "  NSIM = 1", after = pk[1])
  }
  data <- .nmx_run_data(runs, run)
  x <- .nmx_set_data(x, data)
  dir.create(to, recursive = TRUE, showWarnings = FALSE)
  writeLines(x, file.path(to, paste0(run, ".ctl")), useBytes = TRUE)
  file.copy(ext, file.path(to, paste0(run, ".ext")))
  file.copy(lst, file.path(to, paste0(run, ".lst")))
  file.path(to, paste0(run, ".ctl"))
}

# $DATA with the full path of the data file, the options being kept.
.nmx_set_data <- function(x, data) {
  i <- grep("^\\s*\\$DATA", x, ignore.case = TRUE)[1]
  m <- regmatches(x[i], regexec(
    "^(\\s*\\$DATA[A-Za-z]*\\s+)(\"[^\"]*\"|'[^']*'|[^ \t;,]+)(.*)$", x[i],
    ignore.case = TRUE))[[1]]
  if (!length(m)) stop("$DATA could not be read.", call. = FALSE)
  if (grepl(" ", data, fixed = TRUE)) data <- paste0("\"", data, "\"")
  x[i] <- paste0(m[2], data, m[4])
  x
}

# Copy of the results of a run, for an analysis that writes next to them.
.nmx_run_copy <- function(runs, run, to) {
  d <- .nmx_run_dir(runs, run)
  f <- list.files(d, full.names = TRUE)
  f <- f[!dir.exists(f) & !grepl("\\.(exe|docx|pdf|png|jpe?g)$", f, ignore.case = TRUE)]
  to <- file.path(to, paste0(run, ".reg"))
  dir.create(to, recursive = TRUE, showWarnings = FALSE)
  file.copy(f, to)
  x <- .nmx_lines(.nmx_read_text(.nmx_ctl_as_run(runs, run)))
  writeLines(.nmx_set_data(x, .nmx_run_data(runs, run)),
             file.path(to, paste0(run, ".ctl")), useBytes = TRUE)
  to
}

# Launch of an analysis of a finished run. `opt`: list of the settings shown
# in the Analyses view.
.nmx_launch_analysis <- function(dir, runs, run, type, nmfe, opt) {
  ctl <- .nmx_ctl_as_run(runs, run)
  if (is.na(ctl)) stop("No control stream found for ", run, ".", call. = FALSE)
  d <- .nmx_run_dir(runs, run)
  data <- .nmx_run_data(runs, run)
  if (is.na(data) || !file.exists(data)) {
    stop("Data file not found: ", data, call. = FALSE)
  }
  # bootstrap and jackknife read the reference results next to the ctl
  if (type %in% c("bootstrap", "jackknife") &&
      normalizePath(dirname(ctl)) != normalizePath(d)) {
    stop("The control stream is not in the folder of the run (", d, ").",
         call. = FALSE)
  }
  id <- .nmx_new_id()
  out <- .nmx_work_dir(normalizePath(dir, winslash = "/"), type,
                       paste0(run, "_", id))
  cores <- .nmx_int(opt$n_cores, "Runs at the same time", 1L)
  steps <- switch(type,
    vpc = {
      n <- .nmx_int(opt$n_sim, "Number of simulations", 20L)
      copy <- .nmx_vpc_copy(runs, run, out)
      list(list(fun = "nm_vpc_ctl", args = list(
        run = copy, nmfe_path = nmfe, n_sim = n,
        seed = .nmx_int(opt$seed, "Seed", 0L), run_subdir = ".reg",
        n_cores = min(2L, cores))))
    },
    bootstrap = list(list(fun = "nm_bootstrap", args = list(
      ctl = ctl, nmfe_path = nmfe,
      n = .nmx_int(opt$n, "Number of replicates", 2L),
      seed = .nmx_int(opt$seed, "Seed", 0L),
      strata = if (nzchar(opt$strata %||% "")) opt$strata,
      output_dir = out, n_cores = cores))),
    jackknife = list(list(fun = "nm_jackknife", args = list(
      ctl = ctl, nmfe_path = nmfe, strip_cov = TRUE, output_dir = out,
      n_cores = cores))),
    profile = {
      v <- suppressWarnings(as.numeric(c(opt$from, opt$to, opt$by)))
      if (length(v) != 3L || anyNA(v) || v[2] <= v[1] || v[3] <= 0) {
        stop("Give the first value, the last value (larger) and the step (> 0).",
             call. = FALSE)
      }
      list(list(fun = "nm_profile", args = list(
        ctl = ctl, nmfe_path = nmfe, param = opt$param, from = v[1], to = v[2],
        by = v[3], output_dir = out, n_cores = cores)))
    },
    optimize = {
      two <- isTRUE(opt$level2)
      list(list(fun = "nm_optimize_base", args = list(
        run = if (two) .nmx_run_copy(runs, run, out) else d,
        covariates = if (length(opt$covariates)) opt$covariates,
        data = data, level = if (two) 2L else 1L,
        nmfe_path = if (two) nmfe)))
    },
    stop("Unknown analysis: ", type, call. = FALSE))
  steps[[1]]$args <- steps[[1]]$args[!vapply(steps[[1]]$args, is.null, NA)]
  .nmx_job_start(dir, id, type, run, steps, list(where = out))
}

.nmx_int <- function(x, what, min) {
  x <- suppressWarnings(as.numeric(x))
  if (length(x) != 1L || is.na(x) || x < min || x != round(x)) {
    stop(what, ": give a whole number, at least ", min, ".", call. = FALSE)
  }
  as.integer(x)
}

# Simulations ready for nm_vpc(): made by the application or, before, by
# nm_vpc_ctl() in the project. Named vector: label -> path given to nm_vpc().
.nmx_vpc_ready <- function(dir, runs, jobs) {
  out <- character()
  j <- jobs[jobs$type == "vpc" & jobs$state == "done" &
              jobs$note == "Simulations ready", , drop = FALSE]
  for (i in seq_len(nrow(j))) {
    p <- .nmx_work_dir(dir, "vpc", paste0(j$run[i], "_", j$id[i]),
                       paste0(j$run[i], ".ctl"))
    if (file.exists(p)) out[paste0(j$run[i], " (", j$started[i], ")")] <- p
  }
  for (r in if (is.null(runs)) character() else runs$runs$run) {
    has <- function(s) {
      any(file.exists(file.path(dir, c(paste0(r, s, c(".reg", ".nm7", "")), ""),
                                paste0(r, s, ".fit"))))
    }
    if (has("_orig") && has("_sim")) {
      out[paste0(r, " (in the project)")] <- file.path(dir, paste0(r, ".ctl"))
    }
  }
  out
}
