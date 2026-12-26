# Example project of nmpilot copied to a temporary folder, and a fake NONMEM
# (R script called by a small launcher) that gives the outputs of run2, or a
# simulated table for the control streams of a VPC.
ex <- system.file("extdata", "example", package = "nmpilot")

copy_example <- function(name) {
  d <- file.path(tempdir(), name)
  unlink(d, recursive = TRUE)
  dir.create(d)
  file.copy(list.files(ex, full.names = TRUE), d, recursive = TRUE)
  normalizePath(d, winslash = "/")
}

fake_nmfe <- function(sleep = 0) {
  d <- file.path(tempdir(), "fake nm")
  dir.create(d, showWarnings = FALSE)
  r <- file.path(d, "fake.R")
  writeLines(c(
    "a <- commandArgs(TRUE); x <- readLines(a[1]); b <- sub('[.]ctl$', '', a[1])",
    sprintf("Sys.sleep(%s)", sleep),
    sprintf("src <- %s", deparse(file.path(ex, "run2.reg"))),
    "if (any(grepl('BROKEN', x))) quit(status = 1)",
    "data <- sub('^[^ ]+ +([^ ]+).*', '\\\\1', grep('^[$]DATA', x, value = TRUE))",
    "if (!file.exists(data)) stop('no data: ', data)",
    "for (e in c('lst', 'ext', 'phi', 'shk')) file.copy(file.path(src, paste0('run2.', e)), paste0(b, '.', e), overwrite = TRUE)",
    "if (any(grepl('FILE=sdtab', x))) file.copy(file.path(src, 'sdtab2'), 'sdtab2', overwrite = TRUE)",
    "f <- grep('FILE=.*_(orig|sim).fit', x, value = TRUE)",
    "if (length(f)) {",
    "  t <- read.table(file.path(src, 'sdtab2'), skip = 1, header = TRUE)",
    "  n <- if (grepl('_sim', f)) 20 else 1; set.seed(1)",
    "  o <- do.call(rbind, lapply(seq_len(n), function(i) data.frame(i, t$ID, t$TIME, 0, t$MDV,",
    "    if (n > 1) t$PRED * exp(rnorm(nrow(t), 0, .3)) else t$DV, t$PRED, t$IPRED)))",
    "  write.table(o, sub('.*FILE=', '', f), row.names = FALSE, col.names = FALSE)",
    "}"), r)
  rs <- file.path(R.home("bin"), "Rscript")
  if (.Platform$OS.type == "windows") {
    f <- file.path(d, "nmfe76.bat")
    writeLines(c("@echo off", sprintf("\"%s.exe\" --vanilla \"%s\" %%1 %%2",
                                      normalizePath(rs, mustWork = FALSE), normalizePath(r))), f)
  } else {
    f <- file.path(d, "nmfe76")
    writeLines(c("#!/bin/sh", "unset R_TESTS",
                 sprintf("exec '%s' --vanilla '%s' \"$1\" \"$2\"", rs, r)), f)
    Sys.chmod(f, "755")
  }
  normalizePath(f, winslash = "/")
}

wait_job <- function(dir, timeout = 90) {
  t0 <- Sys.time()
  repeat {
    j <- nmexplore:::.nmx_jobs(dir)
    if (nrow(j) && all(j$state != "running")) return(j)
    if (difftime(Sys.time(), t0, units = "secs") > timeout) return(j)
    Sys.sleep(0.3)
  }
}
