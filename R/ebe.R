# Internal helpers: empirical Bayes estimates (EBE) and covariates of a run.

# ETAs of a run, one row per subject: ID, then one column "ETA(n)" each. Read
# in the .phi file; after an EM or Bayesian method it holds PHI(n) and not
# ETA(n), and the ETAs are then looked for in the $TABLE files of the run.
.nmx_ebe <- function(run_dir, run) {
  f <- list.files(run_dir, pattern = "\\.phi$", full.names = TRUE,
                  ignore.case = TRUE)
  f <- c(f[tolower(.nmx_stem(f)) == tolower(run)], f)
  out <- NULL
  if (length(f)) {
    x <- readLines(f[1], warn = FALSE)
    s <- grep("^\\s*TABLE NO", x)
    if (length(s)) x <- x[(max(s) + 1L):length(x)]
    p <- utils::read.table(text = x[nzchar(trimws(x))], header = TRUE,
                           check.names = FALSE)
    k <- grep("^ETA\\([0-9]+\\)$", names(p))
    if (length(k) && "ID" %in% names(p)) out <- p[c("ID", names(p)[k])]
  }
  if (is.null(out)) out <- .nmx_ebe_table(run_dir)
  if (is.null(out)) {
    stop("No ETA found: neither ETA(n) in the .phi file, nor ETA1, ETA2... ",
         "in a $TABLE file of the run.", call. = FALSE)
  }
  out[] <- lapply(out, as.numeric)
  out <- out[!duplicated(out$ID), , drop = FALSE]
  vary <- vapply(out, function(v) length(unique(v[is.finite(v)])) > 1L, NA)
  vary["ID"] <- TRUE
  if (sum(vary) < 2L) stop("All the ETAs of this run are constant.", call. = FALSE)
  out[vary]
}

.nmx_ebe_table <- function(run_dir) {
  skip <- "\\.(ctl|mod|lst|ext|phi|phm|cov|cor|coi|shk|shm|grd|xml|cpu|smr|exe|csv|docx|png|jpe?g|pdf)$"
  f <- list.files(run_dir, full.names = TRUE)
  f <- f[!dir.exists(f) & !grepl(skip, f, ignore.case = TRUE)]
  for (g in f) {
    h <- tryCatch(readLines(g, n = 2L, warn = FALSE), error = function(e) "")
    if (length(h) < 2L || !grepl("^\\s*TABLE NO", h[1], useBytes = TRUE)) next
    nm <- strsplit(trimws(h[2]), "[ ,]+")[[1]]
    k <- grep("^ETA?_?\\(?[0-9]+\\)?$", nm, ignore.case = TRUE)
    if (!length(k) || !"ID" %in% nm) next
    x <- readLines(g, warn = FALSE)
    x <- x[grepl("^\\s*[-+.0-9]", x)]
    d <- utils::read.table(text = gsub(",", " ", x, fixed = TRUE), header = FALSE)
    if (ncol(d) != length(nm)) next
    d <- d[c(match("ID", nm), k)]
    names(d) <- c("ID", sprintf("ETA(%s)", gsub("\\D", "", nm[k])))
    return(d)
  }
  NULL
}

# Parameter of each ETA, from nm_identify_parameters(): "ETA(1)" -> "CL".
.nmx_eta_labels <- function(ctl, etas) {
  out <- stats::setNames(rep("", length(etas)), etas)
  m <- tryCatch(suppressWarnings(suppressMessages(
    nmpilot::nm_identify_parameters(ctl, likely_pk_only = FALSE)$mapping_detail_all)),
    error = function(e) NULL)
  if (is.null(m) || !nrow(m)) return(out)
  m <- m[m$element_type == "ETA", , drop = FALSE]
  m <- m[order(m$depth), , drop = FALSE]
  hit <- match(etas, m$symbol)
  out[!is.na(hit)] <- as.character(m$pk_parameter[hit[!is.na(hit)]])
  out
}

# Columns that are not covariates.
.nmx_not_cov <- c("ID", "TIME", "DV", "LNDV", "LDV", "AMT", "DOSE", "RATE", "DUR",
                  "EVID", "MDV", "CMT", "II", "ADDL", "SS", "TAD", "TAFD", "DATE",
                  "DAT1", "DAT2", "DAT3", "BLQ", "BQL", "CENS", "LLOQ", "OCC",
                  "L1", "L2", "DVID", "FLAG", "REP", "NSIM", "PCMT", "CONT")

# Covariates of the data file, one row per subject (first record, as in
# nm_wasserstein()). The names are those of the header or, without header,
# those of $INPUT. Attribute "varying": covariates that change within a subject.
.nmx_covariates <- function(data, ctl) {
  if (is.na(data) || !file.exists(data)) {
    stop("Data file not found: ", data, call. = FALSE)
  }
  x <- .nmx_lines(.nmx_read_text(data))
  x <- x[nzchar(trimws(x))]
  sep <- if (grepl(",", x[1], fixed = TRUE)) "," else if (grepl(";", x[1], fixed = TRUE)) ";" else ""
  is_num <- grepl("^\\s*[-+.0-9]", x)
  nm <- if (!is_num[1]) {
    h <- sub("^[#@;]+\\s*", "", x[1])
    trimws(gsub("\"", "", strsplit(trimws(h), if (nzchar(sep)) sep else "\\s+")[[1]]))
  } else .nmx_input(ctl)
  d <- utils::read.table(text = x[is_num], header = FALSE, sep = sep,
                         na.strings = c(".", "", "NA"), fill = TRUE,
                         stringsAsFactors = FALSE, strip.white = TRUE,
                         comment.char = "")
  k <- min(length(nm), ncol(d))
  d <- d[seq_len(k)]
  names(d) <- make.unique(nm[seq_len(k)], sep = "_")
  i <- match("ID", toupper(names(d)))
  if (is.na(i)) stop("No ID column in the data file.", call. = FALSE)
  names(d)[i] <- "ID"
  d$ID <- suppressWarnings(as.numeric(d$ID))
  d <- d[!is.na(d$ID), , drop = FALSE]
  cov <- names(d)[!toupper(names(d)) %in% .nmx_not_cov & nzchar(names(d))]
  varying <- cov[vapply(cov, function(v) {
    any(tapply(d[[v]], d$ID, function(z) length(unique(z[!is.na(z)])) > 1L))
  }, NA)]
  one <- d[!duplicated(d$ID), c("ID", cov), drop = FALSE]
  use <- cov[vapply(cov, function(v) length(unique(one[[v]][!is.na(one[[v]])])) > 1L, NA)]
  structure(one[c("ID", use)], varying = intersect(varying, use))
}

# DV column of a data file: `choices`, the columns that can be it, and
# `default`, the one read as DV by $INPUT (matched by position), else the first.
.nmx_dv_column <- function(file, ctl) {
  h <- names(utils::read.csv(file, nrows = 1L, check.names = FALSE))
  cand <- unique(h[grepl("^DV", h, ignore.case = TRUE)])
  i <- if (is.na(ctl)) NA else match("DV", .nmx_input(ctl, prefer = "DV"))
  used <- if (is.na(i) || i > length(h)) NA else h[i]
  exact <- h[toupper(h) == "DV"]
  # nm_read_csv() takes a column named DV by itself: no other choice then
  if (length(exact) == 1L) return(list(choices = "DV", default = "DV"))
  if (length(exact) > 1L) stop("Several columns of the data file are named DV.", call. = FALSE)
  cand <- unique(c(used[!is.na(used)], cand))
  if (!length(cand)) stop("No DV column in the data file.", call. = FALSE)
  list(choices = cand, default = cand[1])
}

# Labels of $INPUT, in the order of the columns. For an item with two names
# (DV=CONC), the first one, or `prefer` when it is one of them.
.nmx_input <- function(ctl, prefer = NULL) {
  x <- sub(";.*$", "", .nmx_lines(.nmx_read_text(ctl)))
  rec <- cumsum(grepl("^\\s*\\$", x))
  s <- unique(rec[grepl("^\\s*\\$INPUT", x, ignore.case = TRUE)])
  x <- sub("^\\s*\\$INPUT\\S*", "", x[rec %in% s], ignore.case = TRUE)
  tok <- strsplit(trimws(paste(x, collapse = " ")), "[, \t]+")[[1]]
  vapply(strsplit(tok, "=", fixed = TRUE), function(p) {
    p <- c(p[!toupper(p) %in% c("DROP", "SKIP")], "DROP")
    if (length(prefer) && prefer %in% toupper(p)) prefer else p[1]
  }, "")
}

.nmx_is_categorical <- function(v, max_levels = 5L) {
  !is.numeric(v) || length(unique(v[!is.na(v)])) <= max_levels
}

# EBE against one covariate, one panel per ETA.
.nmx_plot_ebe <- function(ebe, cov, covariate, labels, shrink = NULL) {
  d <- merge(ebe, cov[c("ID", covariate)], by = "ID")
  etas <- setdiff(names(ebe), "ID")
  lab <- ifelse(nzchar(labels[etas]), paste0(etas, " - ", labels[etas]), etas)
  if (!is.null(shrink)) {
    s <- shrink[etas]
    lab <- ifelse(is.na(s), lab, sprintf("%s\nshrinkage %.0f %%", lab, s))
  }
  long <- do.call(rbind, lapply(seq_along(etas), function(i) {
    data.frame(ID = d$ID, x = d[[covariate]], eta = d[[etas[i]]], panel = lab[i],
               stringsAsFactors = FALSE)
  }))
  long$panel <- factor(long$panel, levels = lab)
  long <- long[!is.na(long$x) & is.finite(long$eta), , drop = FALSE]
  if (!nrow(long)) stop("No subject has both an ETA and this covariate.", call. = FALSE)
  .data <- ggplot2::.data
  cat <- .nmx_is_categorical(cov[[covariate]])
  p <- if (cat) {
    n <- table(d[[covariate]])
    long$x <- factor(long$x, levels = names(n), labels = sprintf("%s\n(n = %d)", names(n), n))
    ggplot2::ggplot(long, ggplot2::aes(.data$x, .data$eta)) +
      ggplot2::geom_boxplot(outlier.shape = NA, fill = "grey92", colour = "grey35") +
      ggplot2::geom_point(colour = "#2166AC", alpha = 0.6, size = 1.8,
                          position = ggplot2::position_jitter(width = 0.12, height = 0,
                                                              seed = 1))
  } else {
    g <- ggplot2::ggplot(long, ggplot2::aes(.data$x, .data$eta)) +
      ggplot2::geom_point(colour = "#2166AC", alpha = 0.6, size = 1.8)
    if (nrow(d) >= 10L) {
      g <- g + ggplot2::geom_smooth(method = "loess", formula = y ~ x, se = TRUE,
                                    colour = "#B2182B", fill = "grey75", linewidth = 0.8)
    }
    g
  }
  p + ggplot2::geom_hline(yintercept = 0, linetype = 2, colour = "grey30") +
    ggplot2::facet_wrap(~ panel, scales = "free_y") +
    ggplot2::labs(x = covariate, y = "Individual deviation (ETA)") +
    ggplot2::theme_bw(base_size = 13)
}
