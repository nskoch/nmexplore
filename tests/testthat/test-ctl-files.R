test_that("control streams are listed, run or not, without those of a VPC", {
  d <- copy_example("nmx_ctl")
  writeLines("$PROBLEM new", file.path(d, "run9.ctl"))
  writeLines("$PROBLEM vpc", file.path(d, "run2_sim.ctl"))
  f <- nmexplore:::.nmx_ctl_files(d, nmexplore:::.nmx_scan(d)$runs)
  expect_setequal(f$run, c("run1", "run2", "run9"))
  expect_true(is.na(f$run_dir[f$run == "run9"]))
  expect_equal(nmexplore:::.nmx_next_name("run2", f), "run3")
  expect_equal(nmexplore:::.nmx_next_name("final", f), "final_2")
  expect_match(nmexplore:::.nmx_check_name("run2", d, f), "already exists")
  expect_match(nmexplore:::.nmx_check_name("../x", d, f), "letters")
  expect_null(nmexplore:::.nmx_check_name("run3", d, f))
})

test_that("the text is read and written in its encoding", {
  f <- tempfile(fileext = ".ctl")
  writeBin(c(charToRaw("; mod\xe8le"), as.raw(c(13, 10)), charToRaw("$PK")), f)
  x <- nmexplore:::.nmx_read_text(f)
  expect_equal(as.character(x), "; mod\u00e8le\n$PK")
  expect_equal(attr(x, "encoding"), "latin1")
  nmexplore:::.nmx_write_text(x, f, "latin1")
  expect_true(as.raw(0xe8) %in% readBin(f, "raw", 100))
})

test_that("the parent and the data file of a new run are written", {
  x <- nmexplore:::.nmx_set_parent(";; 1. Based on: run1\n$PROBLEM a", "run2")
  expect_equal(x, ";; 1. Based on: run2\n$PROBLEM a")
  expect_equal(nmexplore:::.nmx_data_token("$DATA 'a b.csv' IGNORE=@"), "a b.csv")
  expect_equal(nmexplore:::.nmx_data_token("$DATA C:\\x\\d.csv IGNORE=@"), "C:/x/d.csv")
  expect_equal(nmexplore:::.nmx_set_data("$DATA ../d.csv IGNORE=#", "C:/a b/d.csv"),
               "$DATA \"C:/a b/d.csv\" IGNORE=#")
  d <- copy_example("nmx_data")
  r <- nmexplore:::.nmx_scan(d)$runs
  expect_equal(nmexplore:::.nmx_run_data(r, "run2"), file.path(d, "example_data.csv"))
  f <- nmexplore:::.nmx_ctl_files(d, r)
  f <- f[f$run == "run2", ]
  txt <- nmexplore:::.nmx_read_text(f$read)
  expect_equal(nmexplore:::.nmx_new_run_text(txt, f, d), txt)
  other <- file.path(tempdir(), "nmx_other")
  dir.create(other, showWarnings = FALSE)
  # from another folder ../example_data.csv is no longer right
  y <- nmexplore:::.nmx_new_run_text(txt, transform(f, read = file.path(run_dir, "run2.ctl")), other)
  expect_match(y, paste0("$DATA ", file.path(d, "example_data.csv"), " IGNORE=#"), fixed = TRUE)
})
