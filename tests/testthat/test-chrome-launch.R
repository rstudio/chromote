test_that("launch_chrome() uses a unique profile under tempdir() for each launch", {
  launches <- list()
  fake_process <- list(
    new = function(args, ...) {
      launches[[length(launches) + 1L]] <<- args
      stop("spawn failed")
    }
  )
  local_mocked_bindings(process = fake_process, .package = "chromote")

  for (i in seq_len(2)) {
    expect_error(
      launch_chrome("/path/to/chrome", args = character()),
      class = "error_stop_port_search"
    )
  }

  profile_args <- lapply(launches, function(args) {
    grep("^--user-data-dir=", args, value = TRUE)
  })
  expect_identical(lengths(profile_args), c(1L, 1L))
  if (all(lengths(profile_args) == 1L)) {
    profiles <- sub("^--user-data-dir=", "", unlist(profile_args))
    expect_identical(
      normalizePath(dirname(profiles), winslash = "/"),
      rep(normalizePath(tempdir(), winslash = "/"), 2)
    )
    expect_length(unique(profiles), 2)
  }
})

test_that("launch_chrome() preserves explicit user data directories", {
  launch_args <- NULL
  fake_process <- list(
    new = function(args, ...) {
      launch_args <<- args
      stop("spawn failed")
    }
  )
  local_mocked_bindings(process = fake_process, .package = "chromote")

  profile <- file.path(withr::local_tempdir(), "my profile")
  for (profile_args in list(
    paste0("--user-data-dir=", profile),
    c("--user-data-dir", profile)
  )) {
    args <- c("--disable-gpu", profile_args, "--no-first-run")
    expect_error(
      launch_chrome("/path/to/chrome", args = args),
      class = "error_stop_port_search"
    )
    expect_identical(setdiff(args, launch_args), character())
    expect_identical(
      grep("^--user-data-dir($|=)", launch_args, value = TRUE),
      profile_args[[1]]
    )
  }
})

test_that("only the user-data-dir switch suppresses the temporary profile", {
  launch_args <- NULL
  fake_process <- list(
    new = function(args, ...) {
      launch_args <<- args
      stop("spawn failed")
    }
  )
  local_mocked_bindings(process = fake_process, .package = "chromote")

  args <- c("--user-data-directory=other", "--other=--user-data-dir=other")
  expect_error(
    launch_chrome("/path/to/chrome", args = args),
    class = "error_stop_port_search"
  )
  expect_length(grep("^--user-data-dir=", launch_args), 1)
  expect_identical(setdiff(args, launch_args), character())
})

test_that("Chrome creates its default profile under tempdir()", {
  skip_if_no_chromote()

  browser <- Chrome$new()
  p <- browser$get_process()
  withr::defer(browser$close(wait = TRUE))

  profile_arg <- grep("^--user-data-dir=", p$get_cmdline(), value = TRUE)
  expect_length(profile_arg, 1)
  if (length(profile_arg) == 1L) {
    profile <- sub("^--user-data-dir=", "", profile_arg)
    withr::defer(unlink(profile, recursive = TRUE), priority = "last")
    expect_identical(
      normalizePath(dirname(profile), winslash = "/"),
      normalizePath(tempdir(), winslash = "/")
    )
    expect_true(dir.exists(profile))

    p$kill()
    p$wait(10000)
    expect_false(p$is_alive())
    # A forced Chrome shutdown leaves the profile for R's tempdir() cleanup.
    expect_true(dir.exists(profile))
  }
})

test_that("launch_chrome() stops port search when the OS cannot spawn Chrome", {
  attempts <- 0
  original <- rlang::catch_cnd(
    rlang::abort(
      "Cannot spawn process (system error 2)",
      class = "c_error_test"
    )
  )

  fake_process <- list(
    new = function(...) {
      attempts <<- attempts + 1
      rlang::cnd_signal(original)
    }
  )
  local_mocked_bindings(process = fake_process, .package = "chromote")

  err <- expect_error(
    launch_chrome("/path/to/missing-chrome", args = character()),
    class = "error_stop_port_search"
  )

  expect_equal(attempts, 1)
  expect_false(rlang::cnd_inherits(err, "error_no_available_port"))
  expect_identical(err$parent, original)
  expect_match(conditionMessage(err), "/path/to/missing-chrome", fixed = TRUE)
  expect_match(conditionMessage(err), "could not launch", fixed = TRUE)
})

test_that("launch_chrome() passes bare command names to processx unchanged", {
  commands <- character()
  fake_process <- list(
    new = function(command, ...) {
      commands <<- c(commands, command)
      stop("spawn failed")
    }
  )
  local_mocked_bindings(process = fake_process, .package = "chromote")

  expect_error(
    launch_chrome("chrome-not-on-path", args = character()),
    class = "error_stop_port_search"
  )
  expect_identical(commands, "chrome-not-on-path")
})

test_that("launch_chrome() stops after one spawn attempt with real processx", {
  # processx fails in `process$new()` before any process is created, so this
  # does not launch Chrome. The directory exists only for this test and the
  # executable inside it is absent.
  attempts <- 0
  real_process <- processx::process
  fake_process <- list(
    new = function(...) {
      attempts <<- attempts + 1
      real_process$new(...)
    }
  )
  local_mocked_bindings(process = fake_process, .package = "chromote")

  missing <- file.path(withr::local_tempdir(), "chrome")
  err <- expect_error(
    launch_chrome(missing, args = character()),
    class = "error_stop_port_search"
  )

  expect_equal(attempts, 1)
  expect_false(rlang::cnd_inherits(err, "error_no_available_port"))
  expect_false(is.null(err$parent))
  expect_match(conditionMessage(err), missing, fixed = TRUE)
})

test_that("launch_chrome() still retries other ports for retryable errors", {
  # Process starts but dies before exposing the debugging port, which is a
  # generic error that should be retried on a new port. Chrome reports an
  # in-use port with this message and exits without ever serving the port.
  rec <- local_fake_local_chrome(
    process_fn = function(args, index) {
      fake_process(
        args,
        alive = FALSE,
        error_logs = "[ERROR:devtools_http_handler.cc] bind() returned an error: Address already in use"
      )
    }
  )
  local_mocked_bindings(
    chrome_verify = function(...) list(status = 1),
    .package = "chromote"
  )
  withr::local_options(chromote.timeout = 1)

  expect_error(
    launch_chrome("/path/to/chrome", args = character()),
    class = "error_no_available_port"
  )
  expect_length(rec$processes, 10)
  expect_length(unique(fake_spawn_ports(rec)), 10)
  # Each exited process is reaped through its handle and never signaled.
  for (proc in rec$processes) {
    expect_identical(fake_process_actions(proc), "wait")
  }
})

test_that("launch_chrome() cleans up a live process that never serves an endpoint", {
  withr::local_options(chromote.timeout.connect = 0)
  rec <- local_fake_local_chrome(
    process_fn = function(args, index) fake_process(args, listening = FALSE)
  )

  expect_error(
    launch_chrome("/path/to/chrome", args = character()),
    class = "error_no_available_port"
  )

  expect_length(rec$processes, 10)
  expect_length(unique(fake_spawn_ports(rec)), 10)
  for (proc in rec$processes) {
    expect_false(proc$alive)
    expect_identical(fake_process_actions(proc), c("SIGTERM", "wait", "wait"))
  }
})

test_that("launch_chrome() leaves a successful process alive", {
  rec <- local_fake_local_chrome()

  res <- launch_chrome("/path/to/chrome", args = character())

  expect_length(rec$processes, 1)
  proc <- rec$processes[[1]]
  expect_identical(res$process, proc$process)
  expect_identical(res$port, fake_spawn_ports(rec))
  expect_true(proc$alive)
  expect_identical(fake_process_actions(proc), character())

  # Fixed localhost endpoint and the exact origin allowlist.
  args <- rec$spawn_args[[1]]
  expect_true(paste0("--remote-debugging-port=", res$port) %in% args)
  expect_identical(
    grep("^--remote-allow-origins=", args, value = TRUE),
    paste0("--remote-allow-origins=http://127.0.0.1:", res$port)
  )
})

test_that("Chrome$new() runs a supplied launcher once instead of retrying", {
  calls <- 0
  proc <- fake_process(character())
  launcher <- function(path, args) {
    calls <<- calls + 1
    list(process = proc$process, port = 9333L)
  }

  browser <- Chrome$new("/path/to/chrome", character(), .launch = launcher)

  expect_equal(calls, 1)
  expect_identical(browser$get_process(), proc$process)
  expect_identical(browser$get_port(), 9333L)
  expect_identical(browser$get_host(), "127.0.0.1")
  expect_identical(proc$calls, character())
})

test_that("launch_chrome() stops the port search when the browser relaunched itself", {
  skip_on_cran()
  # The fake relauncher below is a shell script
  skip_on_os("windows")
  skip_if(
    !exists("serverSocket", "package:base"),
    "serverSocket() not available"
  )

  rscript <- file.path(R.home("bin"), "Rscript")
  skip_if(!file.exists(rscript), "Rscript not found")

  # A fake DevTools server: serves /json/version like a real browser.
  server_script <- tempfile("chromote-fake-devtools-", fileext = ".R")
  writeLines(
    c(
      "port <- as.integer(commandArgs(trailingOnly = TRUE)[[1]])",
      "srv <- serverSocket(port)",
      "body <- '{\"Browser\": \"FakeRelaunchedBrowser/1.0\"}'",
      "repeat {",
      "  con <- socketAccept(srv, blocking = FALSE, open = 'r+b')",
      "  req <- raw(0)",
      "  # Consume the request before responding, so closing the connection",
      "  # doesn't reset it before the client can read the response.",
      "  deadline <- Sys.time() + 5",
      "  repeat {",
      "    chunk <- readBin(con, 'raw', n = 65536)",
      "    if (length(chunk)) req <- c(req, chunk)",
      "    if (grepl('\\r\\n\\r\\n', rawToChar(req), fixed = TRUE)) break",
      "    if (Sys.time() > deadline) break",
      "    Sys.sleep(0.02)",
      "  }",
      "  writeBin(charToRaw(paste0(",
      "    'HTTP/1.1 200 OK\r\nContent-Type: application/json\r\n',",
      "    'Content-Length: ', length(charToRaw(body)), '\r\n',",
      "    'Connection: close\r\n\r\n', body",
      "  )), con)",
      "  flush(con)",
      "  Sys.sleep(0.05)",
      "  close(con)",
      "}"
    ),
    server_script
  )

  # A fake browser that behaves like Microsoft Edge on Windows (#243): it
  # passes the debugging port to a child process and exits, leaving the port
  # served by the child. It is named "msedge" so that the error carries the
  # Edge-specific advice.
  pidfile <- tempfile("chromote-fake-devtools-pid-")
  relauncher <- file.path(withr::local_tempdir(), "msedge")
  writeLines(
    c(
      "#!/bin/sh",
      "for arg in \"$@\"; do",
      "  case \"$arg\" in",
      "    --remote-debugging-port=*) port=\"${arg#*=}\" ;;",
      "  esac",
      "done",
      sprintf('"%s" --vanilla "%s" "$port" &', rscript, server_script),
      sprintf('echo $! > "%s"', pidfile),
      "exit 0"
    ),
    relauncher
  )
  Sys.chmod(relauncher, "0755")
  withr::defer(tryCatch(
    tools::pskill(as.integer(readLines(pidfile))),
    error = function(e) NULL
  ))

  err <- expect_error(
    launch_chrome(relauncher, args = character()),
    class = "error_browser_relaunch"
  )
  expect_false(rlang::cnd_inherits(err, "error_no_available_port"))

  # The attempt cleanup only touches chromote's own (already exited) process:
  # the relaunched child that now serves the port is left running.
  child_pid <- as.integer(readLines(pidfile))
  expect_true(tools::pskill(child_pid, 0L))

  msg <- paste(err$message, collapse = "\n")
  expect_match(msg, "relaunched itself", fixed = TRUE)
  # Browser-specific advice, keyed by the executable name.
  expect_match(msg, "--edge-skip-compat-layer-relaunch", fixed = TRUE)
})

test_that("sandbox failures produce remediation advice", {
  expect_null(chrome_sandbox_advice(""))
  expect_null(chrome_sandbox_advice("some unrelated launch error"))

  logs <- paste(
    c(
      "[123:456:0724/101010.123:ERROR:zygote_host_impl_linux.cc(125)]",
      "Running as root without --no-sandbox is not supported. See",
      "https://crbug.com/638180."
    ),
    collapse = "\n"
  )
  expect_match(chrome_sandbox_advice(logs), "--no-sandbox")

  expect_match(
    chrome_sandbox_advice("No usable sandbox! Update your kernel"),
    "--no-sandbox"
  )
})
