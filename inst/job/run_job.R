# Runs one job of nmexplore in its own R process, so that it goes on when the
# browser or the application is closed. Usage: Rscript run_job.R <job folder>
# Reads spec.rds; writes pid.txt, then result.rds (value) and end.rds (outcome).
job <- commandArgs(trailingOnly = TRUE)[1]
spec <- readRDS(file.path(job, "spec.rds"))
.libPaths(spec$lib)
writeLines(as.character(Sys.getpid()), file.path(job, "pid.txt"))
end <- list(ok = TRUE, error = NULL)
value <- tryCatch(
  withCallingHandlers({
    v <- NULL
    for (s in spec$steps) {
      v <- do.call(getExportedValue("nmpilot", s$fun), s$args)
    }
    v
  }, warning = function(w) {
    message("Warning: ", conditionMessage(w))
    invokeRestart("muffleWarning")
  }),
  error = function(e) {
    message("Error: ", conditionMessage(e))
    end <<- list(ok = FALSE, error = conditionMessage(e))
    NULL
  })
saveRDS(value, file.path(job, "result.rds"))
end$time <- Sys.time()
# written under another name first: the application never reads half a file
saveRDS(end, file.path(job, "end.tmp"))
invisible(file.rename(file.path(job, "end.tmp"), file.path(job, "end.rds")))
