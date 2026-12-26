test_that("a run, a VPC, a bootstrap and a profile are made by separate processes", {
  skip_on_cran()
  d <- copy_example("nmx_jobs")
  nm <- fake_nmfe()
  r <- nmexplore:::.nmx_scan(d)$runs
  sig <- nmexplore:::.nmx_signature(d)

  nmexplore:::.nmx_launch_analysis(d, r, "run2", "vpc", nm,
                                   list(n_sim = 20, seed = 1, n_cores = 1))
  j <- wait_job(d)
  expect_equal(j$state, "done")
  v <- nmexplore:::.nmx_vpc_ready(d, r, j)
  expect_length(v, 1L)
  p <- suppressMessages(nmpilot::nm_vpc(
    v[[1]], show_hist = FALSE,
    col_names = c("NSIM", "ID", "TIME", "AMT", "MDV", "DV", "PRED", "IPRED")))
  expect_s3_class(p, "ggplot")

  nmexplore:::.nmx_launch_analysis(d, r, "run2", "bootstrap", nm,
                                   list(n = 3, seed = 1, n_cores = 1, strata = ""))
  expect_match(wait_job(d)$note[1], "3 of 3 replicates")
  nmexplore:::.nmx_launch_analysis(d, r, "run2", "profile", nm,
                                   list(param = 1L, from = 4, to = 5, by = 1, n_cores = 1))
  expect_match(wait_job(d)$note[1], "2 of 2 runs")
  # nothing outside _nmexplore was touched, and the project is not read again
  expect_identical(nmexplore:::.nmx_signature(d), sig)

  f <- nmexplore:::.nmx_ctl_files(d, r)
  nmexplore:::.nmx_launch_run(d, f[f$run == "run1", ], nm)
  j <- wait_job(d)
  expect_equal(j$state[1], "done")
  expect_match(j$note[1], "-1224.035")

  # NONMEM fails although the results of the former run are still there
  cat("\n; BROKEN\n", file = file.path(d, "run1.ctl"), append = TRUE)
  Sys.sleep(2.5)
  nmexplore:::.nmx_launch_run(d, f[f$run == "run1", ], nm)
  j <- wait_job(d)
  expect_equal(j$state[1], "failed")
  expect_match(j$note[1], "no result")
})

test_that("an interrupted job and wrong settings are reported", {
  d <- copy_example("nmx_int")
  r <- nmexplore:::.nmx_scan(d)$runs
  job <- file.path(d, "_nmexplore", "jobs", "x")
  dir.create(job, recursive = TRUE)
  saveRDS(list(id = "x", type = "run", run = "run1", created = Sys.time() - 100),
          file.path(job, "spec.rds"))
  expect_equal(nmexplore:::.nmx_jobs(d)$state, "interrupted")
  go <- function(type, ...) nmexplore:::.nmx_launch_analysis(d, r, "run2", type, "nmfe", list(n_cores = 1, ...))
  expect_error(go("bootstrap", n = 1.5, seed = 1), "whole number")
  expect_error(go("profile", param = 1L, from = 2, to = 1, by = 1), "larger")
  expect_error(go("vpc", n_sim = NA, seed = 1), "whole number")
})

test_that("NSIM is added to the copy used for a VPC when the model has none", {
  d <- copy_example("nmx_nsim")
  for (f in file.path(d, c("run2.ctl", "run2.reg/run2.ctl"))) {
    x <- readLines(f)
    writeLines(x[!grepl("NSIM", x)], f)
  }
  r <- nmexplore:::.nmx_scan(d)$runs
  x <- readLines(nmexplore:::.nmx_vpc_copy(r, "run2", file.path(d, "v")))
  expect_equal(sum(grepl("NSIM = 1", x)), 1L)
  expect_equal(grep("NSIM", x), grep("$PK", x, fixed = TRUE) + 1L)
  expect_true(any(grepl(file.path(d, "example_data.csv"), x, fixed = TRUE)))
})
