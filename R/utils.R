# Internal helpers: scanning a project and finding files of a run.
# None of them launches NONMEM or writes files.

# Signature of a project: names, sizes and modification times of the NONMEM
# output files. Two identical signatures mean that nothing changed on disk,
# so the project does not need to be read again.
.nmx_signature <- function(dir) {
  files <- list.files(dir, pattern = "\\.(ext|lst|phi|ctl|mod)$",
                      recursive = TRUE, full.names = TRUE)
  # the files written by the application itself do not count
  files <- files[!grepl("/_nmexplore/", files, fixed = TRUE)]
  if (length(files) == 0L) return("")
  info <- file.info(files)
  paste(files, info$size, as.numeric(info$mtime), collapse = "|")
}

# Read a project with nmpilot. Returns a list with the nm_runs object
# (or NULL), an error message (or NULL), the signature and the time.
.nmx_scan <- function(dir) {
  out <- list(runs = NULL, error = NULL, signature = "", time = Sys.time(),
              dir = dir)
  if (!nzchar(dir) || !dir.exists(dir)) {
    out$error <- paste0("Directory not found: ", dir)
    return(out)
  }
  out$signature <- .nmx_signature(dir)
  res <- tryCatch(
    suppressMessages(suppressWarnings(
      nmpilot::nm_extract_runs(dir, verbose = FALSE))),
    error = function(e) e
  )
  if (inherits(res, "error")) {
    out$error <- conditionMessage(res)
  } else if (is.null(res$runs) || nrow(res$runs) == 0L) {
    out$error <- "No NONMEM run found in this directory."
  } else {
    out$runs <- .nmx_drop_vpc(res)
  }
  out
}

# Without the two runs (<run>_orig, <run>_sim) that nm_vpc_ctl() adds in a
# project for the VPC of a run: they are not models.
.nmx_drop_vpc <- function(runs) {
  all <- runs$runs$run
  vpc <- all[.nmx_is_vpc_name(all, all)]
  if (!length(vpc)) return(runs)
  runs$runs <- runs$runs[!runs$runs$run %in% vpc, , drop = FALSE]
  runs$params <- runs$params[!runs$params$run %in% vpc, , drop = FALSE]
  runs
}

# Status in plain words, from the columns of nm_extract_runs().
.nmx_status <- function(runs) {
  r <- runs$runs
  st <- ifelse(is.na(r$ofv), "no result",
        ifelse(!r$min_ok, "minimization failed",
        ifelse(r$cov_ok, "converged, covariance OK",
                         "converged, no covariance")))
  st
}

# Table of the runs shown in the Runs view.
.nmx_runs_table <- function(runs) {
  r <- runs$runs
  num <- function(x, d) round(as.numeric(x), d)
  # parent and description, read in the control streams by nm_runs_table()
  t <- tryCatch(suppressMessages(suppressWarnings(
    as.data.frame(nmpilot::nm_runs_table(runs, verbose = FALSE)))),
    error = function(e) NULL)
  i <- if (is.null(t)) rep(NA_integer_, nrow(r)) else match(r$run, t$run)
  col <- function(v) if (is.null(t)) rep(NA, nrow(r)) else t[[v]][i]
  data.frame(
    Run          = r$run,
    Description  = as.character(col("description")),
    Parent       = as.character(col("parent")),
    Status       = .nmx_status(runs),
    OFV          = num(r$ofv, 2),
    dOFV         = num(r$dOFV, 2),
    `dOFV parent` = num(col("dofv_parent"), 2),
    `N par`      = r$n_par,
    AIC          = num(r$aic, 1),
    BIC          = num(r$bic, 1),
    `Max shrink (%)` = num(r$max_eta_shrink, 1),
    `RSE > 50 % (%)` = num(r$pct_rse_gt50, 1),
    Method       = r$est_methods,
    check.names  = FALSE,
    stringsAsFactors = FALSE
  )
}

# One row of nm_extract_runs() as a two-column summary.
.nmx_run_summary <- function(runs, run) {
  r <- runs$runs[runs$runs$run == run, , drop = FALSE]
  if (nrow(r) == 0L) return(NULL)
  val <- function(x) {
    x <- x[[1]]
    if (is.null(x) || length(x) == 0L || all(is.na(x))) return("")
    if (is.numeric(x)) return(format(round(x, 3), big.mark = ""))
    paste(as.character(x), collapse = "; ")
  }
  data.frame(
    Item  = c("Status", "Minimization", "Covariance step", "OFV",
              "dOFV (vs best)", "Estimated parameters", "AIC", "BIC",
              "Max ETA shrinkage (%)", "Parameters with RSE > 50 % (%)",
              "Estimation method", "Comments", "Warnings", "Directory"),
    Value = c(.nmx_status(list(runs = r)), val(r$min_status),
              val(r$cov_status), val(r$ofv), val(r$dOFV), val(r$n_par),
              val(r$aic), val(r$bic), val(r$max_eta_shrink),
              val(r$pct_rse_gt50), val(r$est_methods),
              val(r$status_comment), val(r$warnings), val(r$dir)),
    stringsAsFactors = FALSE
  )
}

# Parameter estimates of one run.
.nmx_params <- function(runs, run) {
  p <- runs$params
  if (is.null(p) || nrow(p) == 0L) return(NULL)
  p <- p[p$run == run, , drop = FALSE]
  if (nrow(p) == 0L) return(NULL)
  data.frame(
    Type      = p$type,
    Name      = p$name,
    Estimate  = signif(p$value, 4),
    Fixed     = ifelse(p$fixed, "yes", ""),
    `RSE (%)` = round(p$rse_pct, 1),
    `Shrinkage (%)` = round(p$shrinkage, 1),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
}

# Directory of a run.
.nmx_run_dir <- function(runs, run) {
  d <- runs$runs$dir[runs$runs$run == run]
  if (length(d) == 0L || is.na(d[1])) return(NA_character_)
  d[1]
}

# sdtab file of a run (sdtab*, then *.fit), or NA.
.nmx_find_sdtab <- function(run_dir) {
  if (is.na(run_dir) || !dir.exists(run_dir)) return(NA_character_)
  f <- list.files(run_dir, pattern = "^sdtab", full.names = TRUE)
  if (length(f) == 0L) f <- list.files(run_dir, pattern = "\\.fit$",
                                        full.names = TRUE)
  if (length(f) == 0L) return(NA_character_)
  f[1]
}

# VPC images already produced in the project (name containing "vpc").
.nmx_find_vpc <- function(dir) {
  if (!dir.exists(dir)) return(character(0))
  f <- list.files(dir, pattern = "vpc.*\\.(png|jpe?g)$", recursive = TRUE,
                  full.names = TRUE, ignore.case = TRUE)
  sort(f)
}
