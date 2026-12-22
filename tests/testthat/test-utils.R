ex <- system.file("extdata", "example", package = "nmpilot")

test_that("the example project is read", {
  p <- nmexplore:::.nmx_scan(ex)
  expect_null(p$error)
  expect_s3_class(p$runs, "nm_runs")
  expect_setequal(p$runs$runs$run, c("run1", "run2"))
  expect_true(nzchar(p$signature))
})

test_that("a missing or empty directory gives a message, not an error", {
  p <- nmexplore:::.nmx_scan(file.path(tempdir(), "does_not_exist"))
  expect_match(p$error, "Directory not found")
  empty <- file.path(tempdir(), "nmx_empty")
  dir.create(empty, showWarnings = FALSE)
  p <- nmexplore:::.nmx_scan(empty)
  expect_false(is.null(p$error))
  expect_null(p$runs)
})

test_that("the signature changes only when an output file changes", {
  tmp <- file.path(tempdir(), "nmx_sig")
  unlink(tmp, recursive = TRUE)
  dir.create(tmp)
  file.copy(list.files(ex, full.names = TRUE), tmp, recursive = TRUE)
  s1 <- nmexplore:::.nmx_signature(tmp)
  expect_identical(s1, nmexplore:::.nmx_signature(tmp))
  ext <- list.files(tmp, pattern = "\\.ext$", recursive = TRUE,
                    full.names = TRUE)[1]
  cat("\n", file = ext, append = TRUE)
  expect_false(identical(s1, nmexplore:::.nmx_signature(tmp)))
})

test_that("tables of the runs, of a run and of its parameters", {
  r <- nmexplore:::.nmx_scan(ex)$runs
  t <- nmexplore:::.nmx_runs_table(r)
  expect_equal(nrow(t), 2L)
  expect_true(all(c("Run", "Status", "OFV", "dOFV") %in% names(t)))
  expect_true(all(t$Status == "converged, covariance OK"))
  s <- nmexplore:::.nmx_run_summary(r, "run2")
  expect_equal(s$Value[s$Item == "Status"], "converged, covariance OK")
  expect_null(nmexplore:::.nmx_run_summary(r, "no_such_run"))
  p <- nmexplore:::.nmx_params(r, "run2")
  expect_true(nrow(p) > 0)
  expect_true(all(c("Name", "Estimate", "RSE (%)") %in% names(p)))
})

test_that("sdtab and VPC files are found", {
  r <- nmexplore:::.nmx_scan(ex)$runs
  d <- nmexplore:::.nmx_run_dir(r, "run2")
  expect_true(dir.exists(d))
  expect_match(basename(nmexplore:::.nmx_find_sdtab(d)), "^sdtab")
  expect_true(is.na(nmexplore:::.nmx_find_sdtab(NA_character_)))
  tmp <- file.path(tempdir(), "nmx_vpc")
  dir.create(file.path(tmp, "sub"), recursive = TRUE, showWarnings = FALSE)
  file.create(file.path(tmp, "sub", "pcvpc_run2.png"))
  file.create(file.path(tmp, "other.png"))
  v <- nmexplore:::.nmx_find_vpc(tmp)
  expect_equal(basename(v), "pcvpc_run2.png")
})
