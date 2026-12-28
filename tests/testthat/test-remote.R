ex <- system.file("extdata", "example", package = "nmpilot")

test_that("only Tailscale addresses are accepted", {
  ok <- c("100.64.0.1", "100.101.102.103", "100.127.255.254")
  no <- c("100.63.0.1", "100.128.0.1", "192.168.1.10", "0.0.0.0", "127.0.0.1",
          "100.64.0.300", "100.64.0", "fd7a::1", "")
  expect_true(all(vapply(ok, nmexplore:::.nmx_is_tailscale_ip, NA)))
  expect_false(any(vapply(no, nmexplore:::.nmx_is_tailscale_ip, NA)))
})

test_that("remote access needs Tailscale and a password", {
  local_mocked_bindings(.nmx_tailscale_ip = function() NA_character_)
  expect_error(nm_explore(ex, remote = TRUE, password = "long enough"), "Tailscale")
  local_mocked_bindings(.nmx_tailscale_ip = function() "100.64.0.1")
  withr_opt <- options(nmexplore.password = NULL); on.exit(options(withr_opt))
  expect_error(nm_explore(ex, remote = TRUE, password = "short"), "at least 8")
  if (!interactive()) expect_error(nm_explore(ex, remote = TRUE), "at least 8")
  expect_error(nm_explore(ex, password = "long enough"), "remote = TRUE")
})

test_that("tokens are given for the right password only, and expire", {
  t <- 1000
  a <- nmexplore:::.nmx_auth("secret password", now = function() t)
  req <- function(tok) list(HTTP_COOKIE = paste0("other=1; nmexplore=", tok))
  expect_false(a$login("wrong")$ok)
  expect_false(a$login(NULL)$ok)
  x <- a$login("secret password")
  expect_true(x$ok)
  expect_match(x$token, "^[0-9a-f]{64}$")
  expect_true(a$check(req(x$token)))
  expect_false(a$check(req(strrep("0", 64))))
  expect_false(a$check(list()))
  expect_false(a$check(list(HTTP_COOKIE = "nmexplore=")))
  y <- a$login("secret password")
  expect_false(identical(x$token, y$token))
  t <- t + 7 * 86400 + 1
  expect_false(a$check(req(x$token)))
})

test_that("five wrong passwords block the access for one minute", {
  t <- 1000
  a <- nmexplore:::.nmx_auth("secret password", now = function() t)
  for (i in 1:4) expect_false(a$login("wrong")$blocked)
  expect_true(a$login("wrong")$blocked)
  expect_false(a$login("secret password")$ok)
  t <- t + 61
  expect_true(a$login("secret password")$ok)
})

test_that("nothing of the application is sent without the password", {
  app <- nmx_app(ex, password = "secret & p\u00e4ssword")
  call <- function(method, cookie = NULL, body = "") {
    raw <- charToRaw(body)
    req <- new.env()
    req$REQUEST_METHOD <- method; req$PATH_INFO <- "/"; req$QUERY_STRING <- ""
    req$HTTP_COOKIE <- cookie; req$CONTENT_LENGTH <- as.character(length(raw))
    req$rook.input <- list(read = function(...) raw)
    app$httpHandler(req)
  }
  r <- call("GET")
  expect_equal(r$status, 200L)
  expect_match(r$content, "Password")
  expect_false(grepl("shiny|runs_table|nmfe", r$content))
  expect_equal(call("POST", body = "password=wrong")$status, 401L)
  expect_equal(call("POST", body = "")$status, 401L)
  expect_equal(call("POST", body = paste0("password=", strrep("a", 5000)))$status, 401L)
  r <- call("POST", body = "password=secret+%26+p%C3%A4ssword")
  expect_equal(r$status, 303L)
  ck <- r$headers[["Set-Cookie"]]
  expect_match(ck, "HttpOnly; SameSite=Strict")
  r <- call("GET", cookie = sub(";.*", "", ck))
  expect_match(as.character(r$content), "runs_table")
})
