# Remote access: the application listens only on the Tailscale address of the
# computer, and asks for a password.
#
# The password is checked on the server, before anything of the application is
# sent. A right password gives the browser a cookie holding a random token.
# The token is checked twice: when the page is asked for, and when the page
# opens its session (a session can be opened without having asked for the page).

.nmx_cookie <- "nmexplore"

# IPv4 address of this computer in its Tailscale network (100.64.0.0/10),
# NA when Tailscale is not installed or not connected.
.nmx_tailscale_ip <- function() {
  exe <- c(Sys.which("tailscale"), "C:/Program Files/Tailscale/tailscale.exe",
           "/Applications/Tailscale.app/Contents/MacOS/Tailscale")
  exe <- exe[nzchar(exe) & file.exists(exe)]
  if (!length(exe)) return(NA_character_)
  x <- tryCatch(suppressWarnings(system2(exe[1], c("ip", "-4"), stdout = TRUE,
                                         stderr = FALSE)),
                error = function(e) character(0))
  x <- trimws(x)
  x <- x[vapply(x, .nmx_is_tailscale_ip, logical(1))]
  if (length(x)) unname(x[1]) else NA_character_
}

.nmx_is_tailscale_ip <- function(x) {
  if (!grepl("^[0-9]{1,3}([.][0-9]{1,3}){3}$", x)) return(FALSE)
  p <- as.integer(strsplit(x, ".", fixed = TRUE)[[1]])
  all(p <= 255L) && p[1] == 100L && p[2] >= 64L && p[2] <= 127L
}

# Password given, or option, or asked for (hidden in RStudio).
.nmx_password <- function(password = NULL) {
  if (is.null(password)) password <- getOption("nmexplore.password")
  if (is.null(password) && interactive()) {
    q <- "Password of nmexplore (at least 8 characters)"
    password <- if (requireNamespace("rstudioapi", quietly = TRUE) &&
                    rstudioapi::isAvailable()) {
      rstudioapi::askForPassword(q)
    } else {
      readline(paste0(q, ": "))
    }
  }
  if (!is.character(password) || length(password) != 1L || is.na(password) ||
      nchar(password) < 8L) {
    stop("Remote access needs a password of at least 8 characters.", call. = FALSE)
  }
  enc2utf8(password)
}

# Checks passwords and tokens. After `max_fail` wrong passwords in a row,
# every password is refused for `wait` seconds. A token is valid `days` days,
# and no longer than the application itself.
.nmx_auth <- function(password, max_fail = 5L, wait = 60, days = 7,
                      now = function() as.numeric(Sys.time())) {
  key <- openssl::rand_bytes(32)
  digest <- function(x) as.character(openssl::sha256(charToRaw(enc2utf8(x)), key = key))
  expected <- digest(password)
  tokens <- list()           # digest of the token -> end of validity
  fails <- 0L
  blocked_until <- 0

  list(
    days = days,
    # token (character), "blocked", or NULL for a wrong password
    login = function(x) {
      t <- now()
      if (t < blocked_until) return(list(ok = FALSE, blocked = TRUE))
      if (!is.character(x) || length(x) != 1L || is.na(x) ||
          !identical(digest(x), expected)) {
        fails <<- fails + 1L
        if (fails >= max_fail) {
          fails <<- 0L
          blocked_until <<- t + wait
        }
        return(list(ok = FALSE, blocked = t < blocked_until))
      }
      fails <<- 0L
      token <- paste(as.character(openssl::rand_bytes(32)), collapse = "")
      tokens <<- c(tokens[vapply(tokens, function(e) e > t, logical(1))],
                   stats::setNames(list(t + days * 86400), digest(token)))
      list(ok = TRUE, blocked = FALSE, token = token)
    },
    # is this request (page or session) allowed?
    check = function(req) {
      token <- .nmx_cookie_value(req$HTTP_COOKIE)
      if (is.null(token)) return(FALSE)
      end <- tokens[[digest(token)]]
      !is.null(end) && end > now()
    })
}

.nmx_cookie_value <- function(header, name = .nmx_cookie) {
  if (is.null(header) || !length(header) || !nzchar(header)) return(NULL)
  x <- trimws(strsplit(header, ";", fixed = TRUE)[[1]])
  x <- x[startsWith(x, paste0(name, "="))]
  if (!length(x)) return(NULL)
  v <- substring(x[1], nchar(name) + 2L)
  if (grepl("^[0-9a-f]{64}$", v)) v else NULL
}

# Password of the form sent by the login page (NULL when there is none).
.nmx_form_password <- function(req) {
  n <- suppressWarnings(as.numeric(req$CONTENT_LENGTH %||% NA))
  if (is.na(n) || n > 4096) return(NULL)
  body <- tryCatch(rawToChar(req$rook.input$read()), error = function(e) "")
  v <- tryCatch(shiny::parseQueryString(body)$password, error = function(e) NULL)
  if (is.null(v)) return(NULL)
  Encoding(v) <- "UTF-8"
  if (validUTF8(v)) v else NULL
}

.nmx_login_page <- function(message = NULL, status = 200L) {
  page <- c(
    "<!DOCTYPE html><html lang=\"en\"><head><meta charset=\"utf-8\">",
    "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">",
    "<title>nmexplore</title><style>",
    "body{font-family:system-ui,sans-serif;max-width:22rem;margin:15vh auto;padding:0 1rem}",
    "input,button{font-size:1rem;width:100%;padding:.6rem;margin-top:.6rem;box-sizing:border-box}",
    "button{background:#0d6efd;color:#fff;border:0;border-radius:.4rem}",
    "p{color:#b02a37}</style></head><body><h1>nmexplore</h1>",
    "<form method=\"post\" action=\"./\"><label for=\"password\">Password</label>",
    "<input type=\"password\" id=\"password\" name=\"password\" autocomplete=\"current-password\" autofocus required>",
    "<button type=\"submit\">Open</button></form>",
    if (!is.null(message)) sprintf("<p role=\"alert\">%s</p>", message),
    "</body></html>")
  shiny::httpResponse(status, "text/html; charset=UTF-8", paste(page, collapse = "\n"),
                      headers = list("Cache-Control" = "no-store",
                                     "X-Frame-Options" = "DENY"))
}

# Protects an application: `ui()` is built and `server` called only for the
# browsers that gave the password.
.nmx_protected_app <- function(ui, server, auth) {
  page <- function(req) {
    if (identical(req$REQUEST_METHOD, "POST")) {
      x <- auth$login(.nmx_form_password(req))
      if (x$ok) {
        return(shiny::httpResponse(
          303L, "text/plain", "",
          headers = list(
            "Location" = "./", "Cache-Control" = "no-store",
            "Set-Cookie" = sprintf(
              "%s=%s; Path=/; HttpOnly; SameSite=Strict; Max-Age=%d",
              .nmx_cookie, x$token, as.integer(auth$days * 86400)))))
      }
      return(.nmx_login_page(
        if (x$blocked) "Too many wrong passwords. Wait one minute." else "Wrong password.",
        if (x$blocked) 429L else 401L))
    }
    if (!auth$check(req)) return(.nmx_login_page())
    ui()
  }
  attr(page, "http_methods_supported") <- c("GET", "POST")
  shiny::shinyApp(ui = page, server = function(input, output, session) {
    if (!auth$check(session$request)) {
      session$close()
      return(invisible(NULL))
    }
    server(input, output, session)
  })
}
