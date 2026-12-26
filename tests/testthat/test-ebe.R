r <- nmexplore:::.nmx_scan(ex)$runs
d <- nmexplore:::.nmx_run_dir(r, "run1")
ctl <- nmexplore:::.nmx_ctl_as_run(r, "run1")

test_that("EBE, labels and covariates are read", {
  e <- nmexplore:::.nmx_ebe(d, "run1")
  expect_equal(dim(e), c(60L, 4L))
  # first subject, value of the .phi file
  x <- scan(text = readLines(file.path(d, "run1.phi"), n = 3)[3], quiet = TRUE)
  expect_equal(unname(unlist(e[1, ])), x[2:5])
  expect_equal(unname(nmexplore:::.nmx_eta_labels(ctl, names(e)[-1])), c("CL", "V", "KA"))
  cov <- nmexplore:::.nmx_covariates(nmexplore:::.nmx_run_data(r, "run1"), ctl)
  expect_equal(names(cov), c("ID", "WT", "GENO"))
  expect_equal(cov$WT[1], 49.4)
  expect_length(attr(cov, "varying"), 0L)
  for (v in c("WT", "GENO")) {
    p <- nmexplore:::.nmx_plot_ebe(e, cov, v, nmexplore:::.nmx_eta_labels(ctl, names(e)[-1]))
    expect_s3_class(p, "ggplot")
    expect_equal(nrow(p$data), 180L)
    expect_silent(suppressMessages(ggplot2::ggplot_build(p)))
  }
})

test_that("a data file without header takes the names of $INPUT", {
  f <- tempfile(fileext = ".csv")
  writeLines(readLines(nmexplore:::.nmx_run_data(r, "run1"))[-1], f)
  cov <- nmexplore:::.nmx_covariates(f, ctl)
  expect_equal(names(cov), c("ID", "WT", "GENO"))
})

test_that("ETAs are taken in a table when the .phi file holds PHI", {
  t <- file.path(tempdir(), "nmx_em")
  dir.create(t, showWarnings = FALSE)
  writeLines(c("TABLE NO.     1: SAEM", " SUBJECT_NO ID PHI(1) PHC(1,1) OBJ",
               "1 1 0.5 0.1 3", "2 2 0.6 0.1 3"), file.path(t, "a.phi"))
  expect_error(nmexplore:::.nmx_ebe(t, "a"), "No ETA found")
  writeLines(c("TABLE NO.  1", " ID CL ETA1", " 1 5 0.2", " 1 5 0.2", " 2 6 -0.1"),
             file.path(t, "patab1"))
  expect_equal(nmexplore:::.nmx_ebe(t, "a")[["ETA(1)"]], c(0.2, -0.1))
})
