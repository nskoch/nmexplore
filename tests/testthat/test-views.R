test_that("a control stream is changed, saved as a new run and launched", {
  skip_on_cran()
  d <- copy_example("nmx_edit")
  shiny::testServer(nmx_server(d), {
    session$setInputs(dir = d, refresh = "0", nmfe = fake_nmfe(), ctl_run = "run2",
                      ctl_save_as = "new", ctl_name = "run3")
    txt <- as.character(nmexplore:::.nmx_read_text(file.path(d, "run2.ctl")))
    session$setInputs(ctl_text = txt)
    expect_false(edit$changed())
    session$setInputs(ctl_text = sub("(0, 40)", "(0, 45)", txt, fixed = TRUE))
    expect_true(edit$changed())
    session$setInputs(ctl_check = 1)
    expect_match(edit$check(), "+  (0, 45)", fixed = TRUE)
    session$setInputs(ctl_launch = 1)          # refused: not saved
    expect_equal(nrow(nmexplore:::.nmx_jobs(d)), 0L)
    session$setInputs(ctl_save_launch = 1)
    x <- readLines(file.path(d, "run3.ctl"))
    expect_equal(x[1], ";; 1. Based on: run2")
    expect_true(any(grepl("(0, 45)", x, fixed = TRUE)))
    expect_equal(wait_job(d)$state, "done")
    expect_true(file.exists(file.path(d, "run3.reg", "run3.lst")))
    read_project(force = TRUE)
    expect_true("run3" %in% run_names())
    t <- .nmx_runs_table(runs())
    expect_equal(t$Parent[t$Run == "run3"], "run2")
  })
})

test_that("a control stream is replaced only after a confirmation, with a copy kept", {
  d <- copy_example("nmx_replace")
  before <- readLines(file.path(d, "run2.ctl"))
  shiny::testServer(nmx_server(d), {
    session$setInputs(dir = d, refresh = "0", nmfe = "", ctl_run = "run2",
                      ctl_save_as = "replace", ctl_text = "$PROBLEM changed")
    session$setInputs(ctl_save = 1)
    expect_identical(readLines(file.path(d, "run2.ctl")), before)
    session$setInputs(ctl_confirm = 1)
    expect_equal(readLines(file.path(d, "run2.ctl")), "$PROBLEM changed")
    b <- list.files(file.path(d, "_nmexplore", "backup"), full.names = TRUE)
    expect_length(b, 1L)
    expect_identical(readLines(b), before)
    session$setInputs(ctl_confirm = 2)         # a second click does nothing
    expect_length(list.files(dirname(b)), 1L)
  })
})

test_that("covariates, parameters of several runs and data are shown", {
  shiny::testServer(nmx_server(ex), {
    session$setInputs(dir = ex, refresh = "0", ebe_run = "run1", ebe_cov = "WT",
                      ebe_eta = "ETA(1)", wa_eta = "ETA(1)", wa_ref = "run2",
                      wa_perm = 200, par_runs = c("run1", "run2"), par_what = "format",
                      data_run = "run1", data_time = "TIME", data_scale = "linear",
                      data_strat = "", view = "data")
    expect_s3_class(covariates$plot(), "ggplot")
    # the shrinkage shown is that of the Run view
    p <- .nmx_params(runs(), "run1")
    expect_equal(unname(round(covariates$ebe()$shrink, 1)),
                 p$`Shrinkage (%)`[p$Type == "ETA_SD"])
    session$setInputs(wa_go = 1)
    w <- covariates$wasserstein()
    expect_s3_class(w, "nm_wasserstein")
    expect_equal(as.character(w$r2w$run), c("run2", "run1"))
    session$setInputs(scr_go = 1)
    expect_equal(nrow(covariates$screening()), 6L)
    expect_true(all(c("run1", "run2") %in% names(par_table())))
    expect_false(inherits(data$data(), "nmx_error"))
    expect_s3_class(data$plot(), "ggplot")
    expect_s3_class(data$check(), "nm_dataset_check")
  })
})

test_that("with several DV columns, that of $INPUT is read and nothing is asked", {
  d <- copy_example("nmx_dv")
  f <- file.path(d, "example_data.csv")
  x <- readLines(f)
  x[1] <- "#ID,TIME,AMT,DV_mg,EVID,MDV,CMT,WT,GENO,DV_nmol"
  # the second column is ten times the first one
  v <- vapply(strsplit(x[-1], ","), `[`, "", 4)
  x[-1] <- paste0(x[-1], ",", ifelse(v == ".", ".", suppressWarnings(as.numeric(v)) * 10))
  writeLines(x, f)
  shiny::testServer(nmx_server(d), {
    session$setInputs(dir = d, refresh = "0", view = "runs", data_run = "run1",
                      data_time = "TIME", data_scale = "linear", data_strat = "")
    expect_error(data$data())                  # not read while the view is closed
    session$setInputs(view = "data")
    expect_equal(data$data()$dv, list(choices = c("DV_mg", "DV_nmol"), default = "DV_mg"))
    m <- max(data$data()$data$DV, na.rm = TRUE)
    expect_false(any(data$check()$findings$severity == "error"))
    session$setInputs(data_dv = "DV_nmol")
    expect_equal(max(data$data()$data$DV, na.rm = TRUE), 10 * m)
    expect_s3_class(data$plot(), "ggplot")
  })
  ctl <- file.path(d, "a.ctl")
  writeLines(c("$PROBLEM a", "$INPUT ID TIME AMT DROP EVID MDV CMT WT GENO DV=CONC"), ctl)
  expect_equal(nmexplore:::.nmx_dv_column(f, ctl)$default, "DV_nmol")
})
