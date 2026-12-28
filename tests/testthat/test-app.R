ex <- system.file("extdata", "example", package = "nmpilot")

test_that("the user interface is built", {
  ui <- nmx_ui(ex)
  html <- as.character(ui)
  for (v in c("Runs", "Run", "Edit", "Analyses", "Jobs", "Covariates", "Compare",
              "Tree", "VPC", "Data")) {
    expect_match(html, v, fixed = TRUE)
  }
  expect_s3_class(nmx_app(ex), "shiny.appobj")
})

test_that("the server reads the project and shows a run", {
  shiny::testServer(nmx_server(ex), {
    session$setInputs(dir = ex, refresh = "0", run = "run2",
                      gof_type = "dv_pred")
    expect_setequal(run_names(), c("run1", "run2"))
    expect_equal(nrow(runs_df()), 2L)
    g <- gof()
    expect_null(g$error)
    expect_s3_class(g$gof, "nm_gof")
    expect_s3_class(tree(), "nm_model_diagram")
    expect_length(vpc_files(), 0L)
  })
})

test_that("a wrong directory shows a message", {
  shiny::testServer(nmx_server(ex), {
    session$setInputs(dir = file.path(tempdir(), "nope"), refresh = "0")
    session$setInputs(scan = 1)
    expect_match(project()$error, "Directory not found")
    expect_null(runs())
  })
})

test_that("two runs are compared", {
  skip_on_cran()
  shiny::testServer(nmx_server(ex), {
    session$setInputs(dir = ex, refresh = "0", cmp_a = "run1",
                      cmp_b = "run2", cmp_type = "parameters")
    session$setInputs(cmp_go = 1)
    x <- cmp()
    expect_null(x$error)
    expect_s3_class(x$cmp, "nm_compare")
    session$setInputs(cmp_b = "run1", cmp_go = 2)
    expect_match(cmp()$error, "two different runs")
  })
})

test_that("a page that comes back shows the same project, run and view", {
  other <- copy_example("restore")
  shiny::testServer(nmx_server(ex), {
    session$setInputs(dir = ex, refresh = "0", run = "run2")
    session$setInputs(nmx_restore = list(dir = other, run = "run1", ctl_run = "run1",
                                         view = "edit"))
    expect_equal(normalizePath(project()$dir), normalizePath(other))
    expect_setequal(run_names(), c("run1", "run2"))
  })
  # wrong values are ignored
  shiny::testServer(nmx_server(ex), {
    session$setInputs(dir = ex, refresh = "0", run = "run2")
    session$setInputs(nmx_restore = list(dir = "", run = "none", view = "none"))
    expect_equal(project()$dir, ex)
  })
})

test_that("tables scroll sideways without a second header", {
  expect_equal(nmexplore:::.nmx_dom("ftip"), "f<\"nmx-scroll\"t>ip")
  expect_false(any(grepl("scrollX", deparse(nmx_server))))
})
