# Internal helpers: control streams of a project (list, read, check, write).

# Folder where nmexplore keeps its own files (jobs, analyses, backups).
.nmx_work_dir <- function(dir, ...) file.path(dir, "_nmexplore", ...)

.nmx_stem <- function(f) tools::file_path_sans_ext(basename(f))

.nmx_is_run_subdir <- function(d) grepl("\\.(reg|nm7)$", d, ignore.case = TRUE)

# Control stream in a folder, by run name (case ignored), or NA.
.nmx_ctl_in <- function(d, run) {
  f <- list.files(d, pattern = "\\.(ctl|mod)$", full.names = TRUE,
                  ignore.case = TRUE)
  f <- f[tolower(.nmx_stem(f)) == tolower(run)]
  if (length(f)) f[1] else NA_character_
}

# Control stream as it was run (copy of the run folder), else the project one.
.nmx_ctl_as_run <- function(runs, run) {
  d <- .nmx_run_dir(runs, run)
  if (is.na(d)) return(NA_character_)
  f <- .nmx_ctl_in(d, run)
  if (is.na(f) && .nmx_is_run_subdir(d)) f <- .nmx_ctl_in(dirname(d), run)
  f
}

# Control streams of a project, one row per run name:
#   read      file whose text is shown (the project file, else the run copy)
#   write     file written when the control stream is saved
#   run_dir   folder of the results (NA when it was never run)
#   subdir    `run_subdir` argument of nm_run()
.nmx_ctl_files <- function(dir, runs = NULL) {
  row <- function(run, read, write, run_dir, subdir) {
    data.frame(run = run, read = read, write = write, run_dir = run_dir,
               subdir = subdir, stringsAsFactors = FALSE)
  }
  out <- list()
  if (!is.null(runs)) {
    for (i in seq_len(nrow(runs$runs))) {
      run <- runs$runs$run[i]
      d <- runs$runs$dir[i]
      copy <- .nmx_ctl_in(d, run)
      if (.nmx_is_run_subdir(d)) {
        own <- .nmx_ctl_in(dirname(d), run)
        read <- if (is.na(own)) copy else own
        write <- if (is.na(own)) file.path(dirname(d), paste0(run, ".ctl")) else own
        subdir <- sub("^.*(\\.[^.]+)$", "\\1", basename(d))
      } else {
        read <- write <- copy
        subdir <- ""
      }
      if (!is.na(read)) out[[length(out) + 1L]] <- row(run, read, write, d, subdir)
    }
  }
  f <- list.files(dir, pattern = "\\.(ctl|mod)$", full.names = TRUE,
                  ignore.case = TRUE)
  known <- tolower(vapply(out, function(x) x$run, ""))
  for (g in f) {
    run <- .nmx_stem(g)
    if (tolower(run) %in% known) next
    if (.nmx_is_vpc_name(run, c(known, tolower(.nmx_stem(f))))) next
    out[[length(out) + 1L]] <- row(run, g, g, NA_character_, ".reg")
  }
  if (!length(out)) return(row("", "", "", "", "")[0, ])
  do.call(rbind, out)
}

# TRUE for the two runs written by nm_vpc_ctl() for a run of `all`.
.nmx_is_vpc_name <- function(run, all) {
  grepl("_(orig|sim)$", run, ignore.case = TRUE) &
    tolower(sub("_(orig|sim)$", "", run, ignore.case = TRUE)) %in% tolower(all)
}

# Text of a control stream, as UTF-8. The original encoding is kept in the
# attribute "encoding", to write the file back in the same one.
.nmx_read_text <- function(file) {
  x <- sub("\r$", "", readLines(file, warn = FALSE))
  enc <- "UTF-8"
  if (!all(validUTF8(x))) {
    x <- iconv(x, "latin1", "UTF-8")
    enc <- "latin1"
  }
  structure(paste(x, collapse = "\n"), encoding = enc)
}

.nmx_lines <- function(text) {
  x <- strsplit(gsub("\r", "", paste(text, collapse = "\n"), fixed = TRUE),
                "\n", fixed = TRUE)[[1]]
  sub("[ \t]+$", "", x)
}

.nmx_same_text <- function(a, b) {
  trim <- function(x) {
    x <- .nmx_lines(x)
    while (length(x) && !nzchar(x[length(x)])) x <- x[-length(x)]
    x
  }
  identical(trim(a), trim(b))
}

.nmx_write_text <- function(text, file, encoding = "UTF-8") {
  x <- .nmx_lines(text)
  if (identical(encoding, "latin1")) {
    y <- iconv(x, "UTF-8", "latin1")
    if (!anyNA(y)) x <- y
  }
  writeLines(x, file, useBytes = TRUE)
  invisible(file)
}

# Copy of a file kept before it is replaced; returns the path of the copy.
.nmx_backup <- function(file, dir) {
  d <- .nmx_work_dir(dir, "backup")
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
  to <- file.path(d, sprintf("%s_%s.%s", .nmx_stem(file),
                             format(Sys.time(), "%Y%m%d_%H%M%OS3"),
                             tools::file_ext(file)))
  if (!file.copy(file, to)) stop("The former file could not be copied: ", file,
                                 call. = FALSE)
  to
}

# Error message for the name of a new run, or NULL when it can be used.
.nmx_check_name <- function(name, dir, files) {
  if (!grepl("^[A-Za-z0-9][A-Za-z0-9_-]*$", name)) {
    return("Name of the new run: letters, digits, _ and - only.")
  }
  used <- c(files$run, .nmx_stem(list.files(dir, "\\.(ctl|mod)$",
                                            ignore.case = TRUE)))
  busy <- file.exists(file.path(dir, paste0(name, c(".reg", ".nm7", ""))))
  if (tolower(name) %in% tolower(used) || any(busy)) {
    return(paste0("The run ", name, " already exists: choose another name."))
  }
  NULL
}

# Next free name: run2 -> run3, final -> final_2.
.nmx_next_name <- function(run, files) {
  used <- tolower(files$run)
  m <- regmatches(run, regexec("^(.*?)([0-9]+)$", run))[[1]]
  base <- if (length(m)) m[2] else paste0(run, "_")
  k <- if (length(m)) as.numeric(m[3]) else 1
  width <- if (length(m)) nchar(m[3]) else 1L
  repeat {
    k <- k + 1
    name <- paste0(base, formatC(k, width = width, flag = "0", format = "d",
                                 big.mark = ""))
    if (!tolower(name) %in% used) return(name)
  }
}

# Writes the parent of a run at the top, as read by nm_model_diagram().
.nmx_set_parent <- function(text, parent) {
  x <- .nmx_lines(text)
  old <- grepl("^\\s*;+\\s*([0-9]+\\.\\s*)?based\\s+on\\b", x, ignore.case = TRUE)
  paste(c(paste0(";; 1. Based on: ", parent), x[!old]), collapse = "\n")
}

# Data file as written in $DATA (without quotes), or NA.
.nmx_data_token <- function(x) {
  l <- grep("^\\s*\\$DATA", x, ignore.case = TRUE, value = TRUE)
  if (!length(l)) return(NA_character_)
  l <- trimws(sub("^\\s*\\$DATA[A-Z]*\\s*", "", l[1], ignore.case = TRUE))
  f <- if (grepl("^[\"']", l)) sub("^([\"'])(.*?)\\1.*$", "\\2", l, perl = TRUE)
       else sub("[ \t;,].*$", "", l)
  if (nzchar(f)) gsub("\\", "/", f, fixed = TRUE) else NA_character_
}

.nmx_is_full_path <- function(f) grepl("^([A-Za-z]:|/)", f)

# Full path of a data file, a relative one being looked up in `dirs`.
.nmx_find_data <- function(f, dirs) {
  if (is.na(f)) return(NA_character_)
  if (!.nmx_is_full_path(f)) {
    cand <- file.path(dirs, f)
    hit <- cand[file.exists(cand)]
    f <- if (length(hit)) hit[1] else cand[1]
  }
  normalizePath(f, winslash = "/", mustWork = FALSE)
}

# Data file of a run: read from its folder, then from the project folder.
.nmx_run_data <- function(runs, run) {
  ctl <- .nmx_ctl_as_run(runs, run)
  if (is.na(ctl)) return(NA_character_)
  d <- .nmx_run_dir(runs, run)
  .nmx_find_data(.nmx_data_token(.nmx_lines(.nmx_read_text(ctl))),
                 unique(c(dirname(ctl), d, dirname(d))))
}

# Line differences of nm_ctl_check(), without the long unchanged parts.
.nmx_diff <- function(old, new) {
  if (.nmx_same_text(old, new)) return("No change.")
  d <- attr(nmpilot::nm_ctl_check(.nmx_lines(new), reference = .nmx_lines(old)),
            "diff")
  ch <- which(!startsWith(as.character(d), "  "))
  if (!length(ch)) return("Only blank lines or spaces changed.")
  keep <- sort(unique(pmin(length(d), pmax(1L, c(ch - 1L, ch, ch + 1L)))))
  out <- character()
  for (i in seq_along(keep)) {
    if (i > 1L && keep[i] - keep[i - 1L] > 1L) out <- c(out, "...")
    out <- c(out, as.character(d[keep[i]]))
  }
  out
}

# Does the project file differ from the copy of the run? nm_run() writes the
# full path of the data in the copy: the $DATA lines are not compared.
.nmx_changed_since <- function(copy, own) {
  x <- .nmx_lines(.nmx_read_text(copy))
  y <- .nmx_lines(.nmx_read_text(own))
  drop <- function(z) paste(z[!grepl("^\\s*\\$DATA", z, ignore.case = TRUE)], collapse = "\n")
  !.nmx_same_text(drop(x), drop(y))
}
