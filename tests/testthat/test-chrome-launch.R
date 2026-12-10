test_that("launch_chrome() uses a unique profile under tempdir() for each launch", {
  launches <- list()
  fake_process <- list(
    new = function(args, ...) {
      launches[[length(launches) + 1L]] <<- args
      stop("spawn failed")
    }
  )
  local_mocked_bindings(
    process = fake_process,
    port_has_listener = function(port) FALSE,
    .package = "chromote"
  )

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
  local_mocked_bindings(
    process = fake_process,
    port_has_listener = function(port) FALSE,
    .package = "chromote"
  )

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
  local_mocked_bindings(
    process = fake_process,
    port_has_listener = function(port) FALSE,
    .package = "chromote"
  )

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
  local_mocked_bindings(
    process = fake_process,
    port_has_listener = function(port) FALSE,
    .package = "chromote"
  )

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
  local_mocked_bindings(
    process = fake_process,
    port_has_listener = function(port) FALSE,
    .package = "chromote"
  )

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
  local_mocked_bindings(
    process = fake_process,
    port_has_listener = function(port) FALSE,
    .package = "chromote"
  )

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

test_that("port_has_listener() detects a real IPv4 listener without closing it", {
  skip_on_cran()
  skip_if(
    !exists("serverSocket", "package:base"),
    "serverSocket() not available"
  )

  # Bind a real IPv4 listener, retrying until a free port is found.
  srv <- NULL
  port <- NULL
  for (i in seq_len(10)) {
    candidate <- sample(setdiff(1024:49151, unsafe_ports), 1)
    srv <- tryCatch(serverSocket(port = candidate), error = function(e) NULL)
    if (!is.null(srv)) {
      port <- candidate
      break
    }
  }
  skip_if(is.null(srv), "could not bind a test listener")
  withr::defer(if (!is.null(srv)) try(close(srv), silent = TRUE))

  expect_true(port_has_listener(port))
  # A released probe connection does not close the listener.
  expect_true(port_has_listener(port))
  con <- tryCatch(
    socketConnection("127.0.0.1", port, open = "r+b", timeout = 1),
    error = function(e) NULL
  )
  expect_false(is.null(con))
  if (!is.null(con)) {
    close(con)
  }

  close(srv)
  srv <- NULL
  expect_false(port_has_listener(port))
})

test_that("launch_chrome() skips candidates whose port already has a listener", {
  rec <- local_fake_local_chrome()
  probed <- integer()
  local_mocked_bindings(
    port_has_listener = function(port) {
      probed <<- c(probed, port)
      TRUE
    },
    .package = "chromote"
  )

  err <- expect_error(
    launch_chrome("/path/to/chrome", args = character()),
    class = "error_no_available_port"
  )

  # Every candidate was probed and rejected without a single spawn, and the
  # preflight rejection is an ordinary retryable launch error.
  expect_length(rec$spawn_args, 0)
  expect_length(unique(probed), 10)
  expect_false(rlang::cnd_inherits(err, "error_stop_port_search"))
  expect_match(conditionMessage(err), "already has a listener", fixed = TRUE)
})

test_that("launch_chrome() skips the first occupied candidate and spawns on the next", {
  probed <- integer()
  rec <- local_fake_local_chrome()
  local_mocked_bindings(
    port_has_listener = function(port) {
      probed <<- c(probed, port)
      # The first probed candidate is occupied; every later one is clear.
      length(probed) == 1L
    },
    .package = "chromote"
  )

  res <- launch_chrome("/path/to/chrome", args = character())

  expect_length(probed, 2)
  # The occupied candidate never spawned; exactly one process did, on the
  # next (clear) candidate port, and it is the returned process.
  expect_false(probed[[1]] %in% fake_spawn_ports(rec))
  expect_length(rec$processes, 1)
  expect_identical(fake_spawn_ports(rec), probed[2])
  expect_identical(res$process, rec$processes[[1]]$process)
})

test_that("launch_chrome() launches when the preflight finds no listener", {
  # Tolerates the probe/bind race: a clear probe still spawns Chrome.
  probed <- integer()
  rec <- local_fake_local_chrome()
  local_mocked_bindings(
    port_has_listener = function(port) {
      probed <<- c(probed, port)
      FALSE
    },
    .package = "chromote"
  )

  res <- launch_chrome("/path/to/chrome", args = character())

  expect_length(probed, 1)
  expect_length(rec$processes, 1)
  expect_identical(res$process, rec$processes[[1]]$process)
})

test_that("an alive browser that advertises only an IPv6 endpoint is cleaned up and retried", {
  # The occupied-port reproduction: the browser stays alive, cannot serve the
  # requested IPv4 port, and announces an IPv6 DevTools endpoint instead.
  # chromote does not recognize IPv6 endpoints, so the attempt times out,
  # cleans up its own process, and retries on a fresh candidate port. No
  # assertion depends on the browser's log wording.
  withr::local_options(chromote.timeout.connect = 0.2)
  rec <- local_fake_local_chrome(
    process_fn = function(args, index) {
      fake_process(
        args,
        alive = TRUE,
        error_logs = sprintf(
          "DevTools listening on ws://[::1]:%d/devtools/browser/x",
          fake_process_port(args)
        )
      )
    }
  )

  err <- expect_error(
    launch_chrome("/path/to/chrome", args = character()),
    class = "error_no_available_port"
  )
  # The attempts must fail by reaching the endpoint timeout, not by an
  # option-validation error raised before polling starts.
  expect_match(
    paste(conditionMessage(err), conditionMessage(err$parent %||% err)),
    "debugging port not open after 0.2 seconds"
  )

  expect_length(rec$processes, 10)
  expect_length(unique(fake_spawn_ports(rec)), 10)
  # No spawned fake survives its failed attempt.
  for (proc in rec$processes) {
    expect_false(proc$alive)
    expect_identical(fake_process_actions(proc), c("SIGTERM", "wait", "wait"))
  }
})

test_that("a persistent non-port early exit stops after one spawn with its diagnostics", {
  rec <- local_fake_local_chrome(
    process_fn = function(args, index) {
      fake_process(
        args,
        alive = FALSE,
        error_logs = "[FATAL:some_component] Unrelated startup failure",
        stdout_logs = "some stdout content"
      )
    }
  )
  local_mocked_bindings(
    chrome_wait_for_debug_port = function(...) FALSE,
    chrome_verify = function(...) list(status = 1),
    .package = "chromote"
  )

  err <- expect_error(
    launch_chrome("/path/to/chrome", args = character()),
    class = "error_stop_port_search"
  )

  expect_false(rlang::cnd_inherits(err, "error_no_available_port"))
  expect_length(rec$processes, 1)
  msg <- conditionMessage(err)
  expect_match(msg, "Failed to start Chrome.", fixed = TRUE)
  expect_match(msg, "Unrelated startup failure", fixed = TRUE)
  expect_match(msg, rec$processes[[1]]$process$get_error_file(), fixed = TRUE)
  expect_match(msg, rec$processes[[1]]$process$get_output_file(), fixed = TRUE)
})

test_that("a bind-looking message in an exited process is not treated as a port conflict", {
  # No browser serves the debugging port, so the early exit is fatal even
  # though the browser logged something that resembles a bind failure.
  rec <- local_fake_local_chrome(
    process_fn = function(args, index) {
      fake_process(
        args,
        alive = FALSE,
        error_logs = "[ERROR:devtools_http_handler.cc] bind() failed: Address already in use"
      )
    }
  )
  local_mocked_bindings(
    chrome_wait_for_debug_port = function(...) FALSE,
    chrome_verify = function(...) list(status = 1),
    .package = "chromote"
  )

  expect_error(
    launch_chrome("/path/to/chrome", args = character()),
    class = "error_stop_port_search"
  )
  expect_length(rec$processes, 1)
})

test_that("exhausted retries keep the no-available-port classes and the final error", {
  withr::local_options(chromote.timeout.connect = 0)
  rec <- local_fake_local_chrome(
    process_fn = function(args, index) fake_process(args, listening = FALSE)
  )

  err <- expect_error(
    launch_chrome("/path/to/chrome", args = character()),
    class = "error_no_available_port"
  )

  expect_true(rlang::cnd_inherits(err, "chromote_error_no_available_port"))
  # The final attempt's condition is the parent, and its detailed message
  # (including the browser log paths) is the top-level message.
  final <- err$parent
  expect_s3_class(final, "chromote_error_launch_timeout")
  expect_identical(err$message, conditionMessage(final))
  expect_match(conditionMessage(err), "Browser log file: ", fixed = TRUE)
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

test_that("Chrome$initialize() keeps its public signature", {
  expect_named(formals(Chrome$public_methods$initialize), c("path", "args"))
})

test_that("ChromeLaunched adopts a launched process without launching again", {
  rec <- local_fake_local_chrome()
  proc <- fake_process(character())
  res <- list(process = proc$process, port = 9333L)

  browser <- ChromeLaunched$new("/path/to/chrome", res)

  expect_identical(browser$get_process(), proc$process)
  expect_identical(browser$get_port(), 9333L)
  expect_identical(browser$get_host(), "127.0.0.1")
  expect_identical(browser$get_path(), "/path/to/chrome")
  expect_true(browser$is_local())
  expect_identical(proc$calls, character())
  expect_length(rec$processes, 0)
})

test_that("ChromeLaunched is indistinguishable from a plain Chrome", {
  proc <- fake_process(character())
  res <- list(process = proc$process, port = 9333L)
  browser <- ChromeLaunched$new("/path/to/chrome", res)

  rec <- local_fake_local_chrome()
  plain <- Chrome$new("/path/to/chrome", character())

  expect_identical(class(browser), class(plain))
  expect_true(inherits(browser, "Chrome"))
  expect_true(inherits(browser, "Browser"))
  expect_identical(
    sort(names(browser)),
    sort(names(plain))
  )

  copy <- browser$clone()
  expect_identical(class(copy), class(plain))
  expect_identical(copy$get_process(), proc$process)
  expect_identical(copy$get_port(), 9333L)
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

test_that("cleanup kills a descendant that outlives its wrapper's SIGTERM", {
  skip_on_cran()
  skip_on_os("windows")
  skip_if_not_installed("ps")

  # A non-exec wrapper that dies on SIGTERM while its child ignores SIGTERM.
  wrapper <- withr::local_tempfile(fileext = ".sh")
  writeLines(
    c("#!/bin/sh", "(trap '' TERM; exec sleep 300) &", "wait"),
    wrapper
  )
  Sys.chmod(wrapper, "755")

  process <- processx::process$new(
    wrapper,
    stdout = tempfile(),
    stderr = tempfile()
  )
  withr::defer(process$kill())

  child <- NULL
  for (i in 1:50) {
    child <- ps::ps_children(ps::ps_handle(pid = process$get_pid()))
    if (length(child) > 0) {
      break
    }
    Sys.sleep(0.1)
  }
  skip_if(length(child) == 0, "wrapper never spawned its child")
  withr::defer(try(ps::ps_kill(child[[1]]), silent = TRUE))

  attempt <- chrome_attempt_new()
  chrome_attempt_register_process(attempt, process)
  chrome_attempt_cleanup(attempt)

  expect_false(process$is_alive())
  expect_false(ps::ps_is_running(child[[1]]))
})

# `chrome_protocol_endpoint_ready()` must hand the caller's remaining budget to
# the HTTP request, because a listener that accepts but never answers would
# otherwise outlast the polling deadline. These tests replace curl, so nothing
# here can block, and no assertion depends on elapsed time.
local_fake_curl <- function(fetch, .env = parent.frame()) {
  rec <- new.env(parent = emptyenv())
  rec$handles <- list()
  testthat::local_mocked_bindings(
    new_handle = function(...) {
      handle <- list(...)
      rec$handles[[length(rec$handles) + 1L]] <- handle
      handle
    },
    curl_fetch_memory = function(url, handle) {
      rec$url <- url
      fetch(url, handle)
    },
    .package = "curl",
    .env = .env
  )
  rec
}

test_that("chrome_protocol_endpoint_ready() bounds the request by its timeout", {
  rec <- local_fake_curl(function(url, handle) list(status_code = 200L))

  expect_true(chrome_protocol_endpoint_ready(9222L, timeout = 0.25))
  expect_identical(rec$url, "http://127.0.0.1:9222/json/protocol")
  expect_identical(
    rec$handles,
    list(list(timeout_ms = 250L, connecttimeout_ms = 250L))
  )

  # Partial milliseconds round up, and the budget never reaches zero (curl
  # treats 0 as "no limit").
  chrome_protocol_endpoint_ready(9222L, timeout = 0.0004)
  expect_identical(rec$handles[[2]]$timeout_ms, 1L)
  chrome_protocol_endpoint_ready(9222L, timeout = 0)
  expect_identical(rec$handles[[3]]$timeout_ms, 1L)
})

test_that("chrome_protocol_endpoint_ready() signals every failure as an error", {
  # A timeout or refused connection is an error from curl.
  local_fake_curl(function(url, handle) stop("Timeout was reached"))
  expect_error(chrome_protocol_endpoint_ready(9222L), "Timeout was reached")
})

test_that("chrome_protocol_endpoint_ready() rejects a non-200 response", {
  local_fake_curl(function(url, handle) list(status_code = 404L))
  expect_error(chrome_protocol_endpoint_ready(9222L), "HTTP 200")
})

test_that("launch_chrome_impl() passes the remaining budget to the endpoint check", {
  withr::local_options(chromote.timeout.connect = 5)
  budgets <- numeric()
  rec <- local_fake_local_chrome(
    process_fn = function(args, index) fake_process(args, listening = TRUE)
  )
  local_mocked_bindings(
    chrome_protocol_endpoint_ready = function(port, timeout) {
      budgets <<- c(budgets, timeout)
      TRUE
    },
    .package = "chromote"
  )

  launch_chrome("/path/to/chrome", args = character())

  expect_length(budgets, 1)
  # The remaining budget: positive and never more than the configured total.
  expect_gt(budgets, 0)
  expect_lte(budgets, 5)
})
