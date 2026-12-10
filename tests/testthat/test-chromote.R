test_that("Chromote initializes `default_timeout` from the command timeout option", {
  skip_if_no_chromote()

  withr::local_options(chromote.timeout.command = 42)
  b <- Chromote$new()
  withr::defer(b$close())

  expect_equal(b$default_timeout, 42)

  # Sessions inherit the parent's timeout
  s <- b$new_session(wait_ = TRUE)
  withr::defer(s$close())
  expect_equal(s$default_timeout, 42)
})

# Local launch-attempt lifecycle ------------------------------------------------
#
# These use deterministic fakes (see helper-launch-attempt.R); no browser runs.

test_that("a successful default local attempt leaves its process alive and disarmed", {
  rec <- local_fake_local_chrome()

  b <- Chromote$new()

  expect_length(rec$processes, 1)
  proc <- rec$processes[[1]]
  expect_true(proc$alive)
  expect_identical(fake_process_actions(proc), character())
  expect_length(rec$websockets, 1)
  expect_identical(rec$websockets[[1]]$closed, 0L)
  # The only command sent before ownership was established is the read-only
  # identity request.
  expect_identical(rec$websockets[[1]]$methods, "SystemInfo.getProcessInfo")

  # The browser is the spawned process, with a matching fixed port and the
  # exact origin allowlist.
  expect_identical(b$get_browser()$get_process(), proc$process)
  port <- fake_spawn_ports(rec)
  expect_identical(b$get_browser()$get_port(), port)
  args <- rec$spawn_args[[1]]
  expect_true(paste0("--remote-debugging-port=", port) %in% args)
  expect_identical(
    grep("^--remote-allow-origins=", args, value = TRUE),
    paste0("--remote-allow-origins=http://127.0.0.1:", port)
  )

  # Initialization finished: protocol is fixed and listeners are registered.
  expect_true(bindingIsLocked("protocol", b))
  expect_true(is.function(b$Target$detachedFromTarget))
  expect_false(is.null(b$get_child_loop()))
})

test_that("an occupied candidate is skipped without cleanup before the default attempt", {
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

  b <- Chromote$new()

  # The occupied first candidate produced no process, no WebSocket and no
  # cleanup actions; initialization succeeded on the next candidate.
  expect_length(probed, 2)
  expect_false(probed[[1]] %in% fake_spawn_ports(rec))
  expect_length(rec$processes, 1)
  expect_identical(fake_spawn_ports(rec), probed[2])
  expect_length(rec$websockets, 1)
  proc <- rec$processes[[1]]
  expect_true(proc$alive)
  expect_identical(fake_process_actions(proc), character())
  expect_identical(rec$websockets[[1]]$closed, 0L)
  expect_identical(rec$websockets[[1]]$methods, "SystemInfo.getProcessInfo")
  expect_identical(b$get_browser()$get_process(), proc$process)
})

test_that("an alive process without a usable endpoint is cleaned up on every attempt", {
  withr::local_options(chromote.timeout.connect = 0)
  rec <- local_fake_local_chrome(
    process_fn = function(args, index) fake_process(args, listening = FALSE)
  )

  expect_error(Chromote$new(), class = "error_no_available_port")

  expect_length(rec$processes, 10)
  for (proc in rec$processes) {
    expect_false(proc$alive)
    expect_identical(fake_process_actions(proc), c("SIGTERM", "wait", "wait"))
  }
  # Each attempt used a fresh candidate port.
  expect_length(unique(fake_spawn_ports(rec)), 10)
  # No connection was ever made.
  expect_length(rec$websockets, 0)
})

test_that("a process that ignores SIGTERM is killed and reaped", {
  withr::local_options(chromote.timeout.connect = 0)
  local_mocked_bindings(chrome_attempt_term_grace = 0, .package = "chromote")
  rec <- local_fake_local_chrome(
    process_fn = function(args, index) {
      fake_process(args, term_exits = FALSE)
    }
  )

  expect_error(Chromote$new(), class = "error_no_available_port")

  expect_length(rec$processes, 10)
  for (proc in rec$processes) {
    expect_false(proc$alive)
    expect_identical(
      fake_process_actions(proc),
      c("SIGTERM", "wait", "kill", "wait")
    )
  }
})

test_that("a failed protocol fetch cleans up the attempt, and a retry succeeds", {
  rec <- local_fake_local_chrome(
    protocol_fn = function(index) {
      if (index <= 2) {
        stop("protocol fetch failed")
      }
      fake_protocol_spec()
    }
  )

  b <- Chromote$new()

  expect_length(rec$processes, 3)
  expect_identical(
    vapply(rec$processes, function(p) p$alive, logical(1)),
    c(FALSE, FALSE, TRUE)
  )
  for (i in 1:2) {
    expect_identical(
      fake_process_actions(rec$processes[[i]]),
      c("SIGTERM", "wait", "wait")
    )
    # The failed attempt's own WebSocket was closed.
    expect_identical(rec$websockets[[i]]$closed, 1L)
  }
  expect_identical(fake_process_actions(rec$processes[[3]]), character())
  expect_identical(rec$websockets[[3]]$closed, 0L)
  expect_length(unique(fake_spawn_ports(rec)), 3)

  # The result is the surviving attempt, on the surviving port.
  expect_identical(b$get_browser()$get_process(), rec$processes[[3]]$process)
  expect_identical(b$get_browser()$get_port(), fake_spawn_ports(rec)[[3]])
  expect_true(bindingIsLocked("protocol", b))
})

test_that("a failed WebSocket handshake cleans up the attempt, and a retry succeeds", {
  rec <- local_fake_local_chrome(
    ws_fn = function(index) {
      fake_websocket(connect_error = if (index == 1) "handshake failed")
    }
  )

  b <- Chromote$new()

  expect_length(rec$processes, 2)
  expect_false(rec$processes[[1]]$alive)
  expect_identical(
    fake_process_actions(rec$processes[[1]]),
    c("SIGTERM", "wait", "wait")
  )
  expect_true(rec$processes[[2]]$alive)
  expect_identical(fake_process_actions(rec$processes[[2]]), character())
  expect_identical(b$get_browser()$get_process(), rec$processes[[2]]$process)
})

test_that("a WebSocket that never opens times out, closes, and is retried", {
  withr::local_options(chromote.timeout.connect = 1)
  rec <- local_fake_local_chrome(
    ws_fn = function(index) fake_websocket(open = index > 1)
  )

  b <- Chromote$new()

  expect_length(rec$processes, 2)
  expect_false(rec$processes[[1]]$alive)
  # The connecting socket of the failed attempt was closed.
  expect_identical(rec$websockets[[1]]$closed, 1L)
  expect_true(rec$processes[[2]]$alive)
  expect_identical(b$get_browser()$get_process(), rec$processes[[2]]$process)
})

test_that("failed attempts only signal their own process and send no CDP commands", {
  bystander <- fake_process(c("--remote-debugging-port=9222"), listening = TRUE)
  rec <- local_fake_local_chrome(
    protocol_fn = function(index) stop("protocol fetch failed")
  )

  expect_error(Chromote$new(), class = "error_no_available_port")

  expect_length(rec$processes, 10)
  expect_identical(bystander$calls, character())
  expect_true(bystander$alive)
  # No attempt sent anything over its WebSocket, in particular Browser.close.
  for (ws in rec$websockets) {
    expect_identical(ws$sent, character())
    expect_identical(ws$closed, 1L)
  }
})

test_that("a process-creation failure stops after one attempt with its parent error", {
  original <- rlang::catch_cnd(
    rlang::abort("Cannot spawn process", class = "c_error_test")
  )
  attempts <- 0
  local_mocked_bindings(
    process = list(
      new = function(...) {
        attempts <<- attempts + 1
        rlang::cnd_signal(original)
      }
    ),
    .package = "chromote"
  )
  withr::local_envvar(CHROMOTE_CHROME = "/fake/chrome")

  err <- expect_error(Chromote$new(), class = "error_stop_port_search")

  expect_equal(attempts, 1)
  expect_false(rlang::cnd_inherits(err, "error_no_available_port"))
  expect_identical(err$parent, original)
})

test_that("a browser relaunch stops after one attempt and signals nothing", {
  rec <- local_fake_local_chrome(
    process_fn = function(args, index) {
      fake_process(args, alive = FALSE, listening = FALSE)
    }
  )
  local_mocked_bindings(
    chrome_wait_for_debug_port = function(...) TRUE,
    .package = "chromote"
  )

  expect_error(Chromote$new(), class = "error_browser_relaunch")

  expect_length(rec$processes, 1)
  # The process had already exited: it is reaped through its handle but never
  # signaled, so the unrelated relaunched child is left alone.
  expect_identical(fake_process_actions(rec$processes[[1]]), "wait")
})

test_that("a supplied local browser is cleaned up once on failed initialization", {
  rec <- local_fake_local_chrome(
    protocol_fn = function(index) stop("protocol fetch failed")
  )
  proc <- fake_process(character(), listening = TRUE)
  bystander <- fake_process(character(), listening = TRUE)

  expect_error(
    Chromote$new(browser = FakeLocalBrowser$new(proc)),
    "protocol fetch failed"
  )

  # One attempt only: no process-creation loop for a supplied browser.
  expect_length(rec$spawn_args, 0)
  expect_identical(rec$protocol_fetches, 1L)
  expect_false(proc$alive)
  expect_identical(fake_process_actions(proc), c("SIGTERM", "wait", "wait"))
  expect_identical(rec$websockets[[1]]$closed, 1L)
  expect_identical(bystander$calls, character())
})

test_that("a supplied remote browser never enters local process cleanup", {
  rec <- local_fake_local_chrome(
    protocol_fn = function(index) stop("protocol fetch failed")
  )
  remote <- ChromeRemote$new("127.0.0.1", 9333L)

  expect_error(Chromote$new(browser = remote), "protocol fetch failed")

  expect_length(rec$spawn_args, 0)
  expect_identical(rec$protocol_fetches, 1L)
  # Only the WebSocket chromote opened is closed; there is no process to touch.
  expect_identical(rec$websockets[[1]]$closed, 1L)
  expect_identical(rec$websockets[[1]]$sent, character())
  expect_false(remote$is_local())
})

test_that("a supplied remote browser connects as a single attempt", {
  rec <- local_fake_local_chrome()
  remote <- ChromeRemote$new("127.0.0.1", 9333L)

  b <- Chromote$new(browser = remote)

  expect_length(rec$spawn_args, 0)
  expect_length(rec$websockets, 1)
  expect_identical(rec$websockets[[1]]$closed, 0L)
  # A remote browser skips the ownership check entirely: no CDP command,
  # not even the read-only identity request, is sent during initialization.
  expect_identical(rec$websockets[[1]]$methods, character())
  expect_identical(b$get_browser(), remote)
  expect_true(bindingIsLocked("protocol", b))
})

test_that("the verification hook runs after the handshake and before listeners", {
  rec <- local_fake_local_chrome()
  events <- character()
  attempts_verified <- 0

  VerifyingChromote <- R6::R6Class(
    "VerifyingChromote",
    inherit = Chromote,
    lock_objects = FALSE,
    cloneable = FALSE,
    private = list(
      verify_attempt = function(attempt) {
        events <<- c(events, "verify")
        attempts_verified <<- attempts_verified + 1
        # The attempt is still armed and nothing is locked yet.
        expect_true(attempt$armed)
        expect_false(bindingIsLocked("protocol", self))
        expect_identical(private$ws$readyState(), 1L)
        if (attempts_verified == 1) stop("verification failed")
      },
      register_default_event_listeners = function() {
        events <<- c(events, "listeners")
        super$register_default_event_listeners()
      }
    )
  )

  b <- VerifyingChromote$new()

  # A failing hook fails the attempt and cleans it up; the retry then
  # registers listeners only after its own verification.
  expect_identical(events, c("verify", "verify", "listeners"))
  expect_length(rec$processes, 2)
  expect_false(rec$processes[[1]]$alive)
  expect_identical(rec$websockets[[1]]$closed, 1L)
  expect_true(rec$processes[[2]]$alive)
  expect_true(bindingIsLocked("protocol", b))
})

# Browser ownership verification -------------------------------------------
#
# Before chromote sends any normal browser command to a locally launched
# browser, it must prove that the endpoint belongs to the process it spawned
# (see rstudio/chromote#256). The fake endpoint answers the read-only
# `SystemInfo.getProcessInfo` request with a chosen process list, and records
# every command it receives.

mismatch_responder <- function(pid = 999) {
  force(pid)
  function(method, params, id) {
    if (identical(method, "SystemInfo.getProcessInfo")) {
      list(processInfo = list(list(type = "browser", id = pid, cpuTime = 0)))
    }
  }
}

test_that("a matching CDP browser pid completes initialization", {
  rec <- local_fake_local_chrome()

  b <- Chromote$new()

  proc <- rec$processes[[1]]
  expect_true(proc$alive)
  expect_identical(fake_process_actions(proc), character())
  expect_identical(rec$websockets[[1]]$closed, 0L)
  # Exactly one read-only identity request, sent before any normal command.
  expect_identical(rec$websockets[[1]]$methods, "SystemInfo.getProcessInfo")
  expect_length(rec$websockets[[1]]$sent, 1)
  expect_true(bindingIsLocked("protocol", b))
})

test_that("a pid mismatch retries on a fresh candidate and only then takes control", {
  rec <- local_fake_local_chrome(
    ws_fn = function(index) {
      # The first endpoint reports a foreign browser pid; the retry reports
      # the pid of the process chromote actually spawned.
      fake_websocket(
        respond = if (index == 1) {
          mismatch_responder()
        } else {
          default_cdp_responder()
        }
      )
    }
  )

  b <- Chromote$new()

  expect_length(rec$processes, 2)
  # The mismatched attempt was cleaned up: its process terminated and reaped,
  # its WebSocket closed.
  expect_false(rec$processes[[1]]$alive)
  expect_identical(
    fake_process_actions(rec$processes[[1]]),
    c("SIGTERM", "wait", "wait")
  )
  expect_identical(rec$websockets[[1]]$closed, 1L)
  # Cleanup is disarmed only for the matching attempt.
  expect_true(rec$processes[[2]]$alive)
  expect_identical(fake_process_actions(rec$processes[[2]]), character())
  expect_identical(rec$websockets[[2]]$closed, 0L)
  expect_identical(rec$websockets[[2]]$methods, "SystemInfo.getProcessInfo")
  expect_identical(b$get_browser()$get_process(), rec$processes[[2]]$process)
  # Fresh candidates: the two attempts did not share a port.
  expect_true(length(unique(fake_spawn_ports(rec))) == 2)
  expect_true(bindingIsLocked("protocol", b))
})

test_that("a browser pid that descends from the spawned process passes the ownership check", {
  # A wrapper launcher (e.g. xvfb-run) makes the real browser a child of the
  # process chromote spawned, so the endpoint reports a different pid.
  local_mocked_bindings(
    ps_available = function() TRUE,
    process_child_pids = function(pid) if (pid == 12345L) 4321L else integer(),
    .package = "chromote"
  )
  rec <- local_fake_local_chrome(
    ws_fn = function(index) {
      fake_websocket(respond = default_cdp_responder(pid = 4321))
    }
  )

  b <- Chromote$new()

  # One attempt, no cleanup of any kind, and nothing sent but the identity
  # request.
  expect_length(rec$processes, 1)
  proc <- rec$processes[[1]]
  expect_true(proc$alive)
  expect_identical(fake_process_actions(proc), character())
  expect_length(rec$websockets, 1)
  expect_identical(rec$websockets[[1]]$closed, 0L)
  expect_identical(rec$websockets[[1]]$methods, "SystemInfo.getProcessInfo")
  expect_length(rec$websockets[[1]]$sent, 1)
  expect_true(bindingIsLocked("protocol", b))
})

test_that("a browser pid outside the spawned process's tree still fails and retries", {
  # The spawned process has descendants, but the endpoint's pid is not one of
  # them: the endpoint is foreign.
  local_mocked_bindings(
    ps_available = function() TRUE,
    process_child_pids = function(pid) {
      if (pid == 12345L) c(500L, 501L) else integer()
    },
    .package = "chromote"
  )
  rec <- local_fake_local_chrome(
    ws_fn = function(index) {
      fake_websocket(
        respond = if (index == 1) {
          mismatch_responder()
        } else {
          default_cdp_responder()
        }
      )
    }
  )

  b <- Chromote$new()

  expect_length(rec$processes, 2)
  expect_identical(
    fake_process_actions(rec$processes[[1]]),
    c("SIGTERM", "wait", "wait")
  )
  expect_identical(rec$websockets[[1]]$closed, 1L)
  expect_identical(rec$websockets[[1]]$methods, "SystemInfo.getProcessInfo")
  expect_true(rec$processes[[2]]$alive)
})

test_that("without ps a differing browser pid fails ownership even if it is a descendant", {
  local_mocked_bindings(
    ps_available = function() FALSE,
    process_child_pids = function(pid) {
      stop("the process tree must not be walked")
    },
    .package = "chromote"
  )
  rec <- local_fake_local_chrome(
    ws_fn = function(index) {
      fake_websocket(respond = default_cdp_responder(pid = 4321))
    }
  )

  err <- expect_error(Chromote$new(), class = "error_no_available_port")

  expect_s3_class(err$parent, "chromote_error_browser_ownership")
  for (proc in rec$processes) {
    expect_identical(fake_process_actions(proc), c("SIGTERM", "wait", "wait"))
  }
  for (ws in rec$websockets) {
    expect_identical(ws$methods, "SystemInfo.getProcessInfo")
  }
})

test_that("an exact pid match never consults the process tree", {
  local_mocked_bindings(
    ps_available = function() stop("ps must not be consulted"),
    process_child_pids = function(pid) {
      stop("the process tree must not be walked")
    },
    .package = "chromote"
  )
  rec <- local_fake_local_chrome()

  expect_no_error(Chromote$new())
  expect_length(rec$processes, 1)
})

test_that("pid_is_descendant() walks the process tree to a bounded depth", {
  tree <- list("1" = 2L, "2" = c(3L, 4L), "4" = 5L, "5" = 6L, "6" = 5L)
  local_mocked_bindings(
    ps_available = function() TRUE,
    process_child_pids = function(pid) {
      children <- tree[[as.character(pid)]]
      if (is.null(children)) integer() else children
    },
    .package = "chromote"
  )

  expect_true(pid_is_descendant(1, 2))
  expect_true(pid_is_descendant(1, 3))
  expect_true(pid_is_descendant(1, 5))
  # The pid may arrive as a double (parsed from JSON).
  expect_true(pid_is_descendant(1L, 3))
  # Depth is capped: 6 is four levels below 1 only via 2 -> 4 -> 5 -> 6.
  expect_true(pid_is_descendant(1, 6, max_depth = 4L))
  expect_false(pid_is_descendant(1, 6, max_depth = 3L))
  # Unrelated and ancestor pids are not descendants; a cycle (6 -> 5) does not
  # loop forever.
  expect_false(pid_is_descendant(1, 99))
  expect_false(pid_is_descendant(2, 1))
  expect_false(pid_is_descendant(1, NA))
})

test_that("pid_is_descendant() is FALSE when ps is unavailable or the walk errors", {
  local_mocked_bindings(
    ps_available = function() FALSE,
    process_child_pids = function(pid) 2L,
    .package = "chromote"
  )
  expect_false(pid_is_descendant(1, 2))

  local_mocked_bindings(
    ps_available = function() TRUE,
    process_child_pids = function(pid) stop("no such process"),
    .package = "chromote"
  )
  expect_false(pid_is_descendant(1, 2))
})

test_that("pid_is_descendant() finds a real child process", {
  skip_if_not_installed("ps")
  skip_on_cran()

  child <- processx::process$new(
    file.path(R.home("bin"), "R"),
    c("--vanilla", "-e", "Sys.sleep(30)"),
    supervise = TRUE
  )
  withr::defer(child$kill())

  expect_true(pid_is_descendant(Sys.getpid(), child$get_pid()))
  expect_false(pid_is_descendant(child$get_pid(), Sys.getpid()))
  # An exited or nonexistent expected process fails safe.
  expect_false(pid_is_descendant(.Machine$integer.max, child$get_pid()))
})

test_that("a persistent mismatch exhausts the retry bound without controlling the endpoint", {
  rec <- local_fake_local_chrome(
    ws_fn = function(index) fake_websocket(respond = mismatch_responder())
  )

  expect_error(Chromote$new(), class = "error_no_available_port")

  # Every spawned process was terminated and reaped; every WebSocket closed.
  for (proc in rec$processes) {
    expect_false(proc$alive)
    expect_identical(fake_process_actions(proc), c("SIGTERM", "wait", "wait"))
  }
  for (ws in rec$websockets) {
    expect_identical(ws$closed, 1L)
  }

  # The unrelated endpoints received nothing but the read-only identity
  # request: no Browser.close, no target/session creation, no event
  # registration, no other control command.
  for (ws in rec$websockets) {
    expect_identical(ws$methods, "SystemInfo.getProcessInfo")
  }

  # The final diagnostics name both pids and keep the ownership error as the
  # parent.
  err <- tryCatch(Chromote$new(), error = identity)
  expect_s3_class(err$parent, "chromote_error_browser_ownership")
  expect_match(conditionMessage(err), "pid 12345", fixed = TRUE)
  expect_match(conditionMessage(err), "pid 999", fixed = TRUE)
  # Both pid bullets render as info bullets, not bare lines. The bullet glyph
  # is unicode in interactive sessions and ASCII `i` under testthat; either
  # way the prefix must directly precede the bullet text.
  expect_match(
    conditionMessage(err$parent),
    "[\\u2139i] chromote launched the browser process with pid 12345\\.",
  )
  expect_match(
    conditionMessage(err$parent),
    "[\\u2139i] The endpoint reports a browser process with pid 999\\.",
  )
  # The pid fields live on the ownership error; the exhausted wrapper only
  # carries the message and the parent.
  expect_equal(err$parent$expected_pid, 12345)
  expect_equal(err$parent$observed_pid, 999)
})

test_that("a supplied local browser with a mismatching pid fails its single attempt safely", {
  rec <- local_fake_local_chrome(
    ws_fn = function(index) fake_websocket(respond = mismatch_responder())
  )
  proc <- fake_process(character(), listening = TRUE)

  # No process-creation loop for a supplied browser: one attempt, then the
  # ownership error surfaces directly.
  expect_error(
    Chromote$new(browser = FakeLocalBrowser$new(proc)),
    class = "chromote_error_browser_ownership"
  )

  expect_length(rec$websockets, 1)
  expect_false(proc$alive)
  expect_identical(fake_process_actions(proc), c("SIGTERM", "wait", "wait"))
  expect_identical(rec$websockets[[1]]$closed, 1L)
  expect_identical(rec$websockets[[1]]$methods, "SystemInfo.getProcessInfo")
})

test_that("an identity request error is retained as the parent of the ownership error", {
  rec <- local_fake_local_chrome(
    ws_fn = function(index) {
      fake_websocket(respond = function(method, params, id) {
        if (identical(method, "SystemInfo.getProcessInfo")) {
          fake_cdp_error("Method not found")
        }
      })
    }
  )

  expect_error(Chromote$new(), class = "error_no_available_port")
  # The endpoint still only ever saw the read-only identity request.
  for (ws in rec$websockets) {
    expect_identical(ws$methods, "SystemInfo.getProcessInfo")
    expect_identical(ws$closed, 1L)
  }

  err <- tryCatch(Chromote$new(), error = identity)
  expect_s3_class(err$parent, "chromote_error_browser_ownership")
  expect_match(conditionMessage(err$parent), "identity request", fixed = TRUE)
  # The CDP error itself is retained one level further down.
  expect_s3_class(err$parent$parent, "chromote_error_command")
  expect_match(
    conditionMessage(err$parent$parent),
    "Method not found",
    fixed = TRUE
  )
})

test_that("an unavailable SystemInfo domain fails ownership without control", {
  rec <- local_fake_local_chrome(
    protocol_fn = function(index) fake_protocol_spec(system_info = FALSE)
  )

  expect_error(Chromote$new(), class = "error_no_available_port")
  # Nothing at all could be sent, and no attempt was left alive.
  for (ws in rec$websockets) {
    expect_identical(ws$methods, character())
    expect_identical(ws$closed, 1L)
  }
  for (proc in rec$processes) {
    expect_false(proc$alive)
  }

  err <- tryCatch(Chromote$new(), error = identity)
  expect_s3_class(err$parent, "chromote_error_browser_ownership")
  expect_match(
    conditionMessage(err$parent),
    "SystemInfo.getProcessInfo",
    fixed = TRUE
  )
})

test_that("a stale grafted SystemInfo binding from a failed attempt is not trusted", {
  # Attempt 1 mismatches with SystemInfo in its protocol; attempt 2's protocol
  # no longer exposes the domain. The stale domain binding attempt 1 grafted
  # onto the Chromote must not be used to send anything.
  rec <- local_fake_local_chrome(
    ws_fn = function(index) {
      fake_websocket(respond = if (index == 1) mismatch_responder())
    },
    protocol_fn = function(index) fake_protocol_spec(system_info = index == 1)
  )

  expect_error(Chromote$new(), class = "error_no_available_port")

  expect_identical(rec$websockets[[1]]$methods, "SystemInfo.getProcessInfo")
  for (i in seq_along(rec$websockets)[-1]) {
    expect_identical(rec$websockets[[i]]$methods, character())
  }
  for (ws in rec$websockets) {
    expect_identical(ws$closed, 1L)
  }
  for (proc in rec$processes) {
    expect_false(proc$alive)
  }

  err <- tryCatch(Chromote$new(), error = identity)
  expect_s3_class(err$parent, "chromote_error_browser_ownership")
  expect_match(
    conditionMessage(err$parent),
    "SystemInfo.getProcessInfo",
    fixed = TRUE
  )
})

test_that("an unanswered identity request times out into the same safe cleanup", {
  rec <- local_fake_local_chrome(
    ws_fn = function(index) {
      fake_websocket(respond = function(method, params, id) NULL)
    }
  )
  proc <- fake_process(character(), listening = TRUE)

  withr::local_options(chromote.timeout.command = 1)
  err <- tryCatch(
    Chromote$new(browser = FakeLocalBrowser$new(proc)),
    error = identity
  )

  # The unanswered identity request's command timeout is retained as the
  # parent, and the attempt was still cleaned up.
  expect_s3_class(err, "chromote_error_browser_ownership")
  expect_s3_class(err$parent, "chromote_error_command_timeout")
  expect_false(proc$alive)
  expect_identical(fake_process_actions(proc), c("SIGTERM", "wait", "wait"))
  expect_identical(rec$websockets[[1]]$closed, 1L)
  expect_identical(rec$websockets[[1]]$methods, "SystemInfo.getProcessInfo")
})

test_that("a result without exactly one usable browser pid fails ownership", {
  # No browser entry at all.
  rec <- local_fake_local_chrome(
    ws_fn = function(index) {
      fake_websocket(respond = function(method, params, id) {
        if (identical(method, "SystemInfo.getProcessInfo")) {
          list(processInfo = list(list(type = "renderer", id = 2, cpuTime = 0)))
        }
      })
    }
  )
  expect_error(
    Chromote$new(browser = FakeLocalBrowser$new(fake_process(character()))),
    "browser process entry"
  )

  # Two browser entries.
  rec <- local_fake_local_chrome(
    ws_fn = function(index) {
      fake_websocket(respond = function(method, params, id) {
        if (identical(method, "SystemInfo.getProcessInfo")) {
          list(
            processInfo = list(
              list(type = "browser", id = 12345, cpuTime = 0),
              list(type = "browser", id = 12346, cpuTime = 0)
            )
          )
        }
      })
    }
  )
  err <- tryCatch(
    Chromote$new(browser = FakeLocalBrowser$new(fake_process(character()))),
    error = identity
  )
  expect_s3_class(err, "chromote_error_browser_ownership")
  expect_match(conditionMessage(err), "2 browser process entries", fixed = TRUE)

  # A browser entry without a usable pid.
  rec <- local_fake_local_chrome(
    ws_fn = function(index) {
      fake_websocket(respond = function(method, params, id) {
        if (identical(method, "SystemInfo.getProcessInfo")) {
          list(processInfo = list(list(type = "browser", cpuTime = 0)))
        }
      })
    }
  )
  err <- tryCatch(
    Chromote$new(browser = FakeLocalBrowser$new(fake_process(character()))),
    error = identity
  )
  expect_s3_class(err, "chromote_error_browser_ownership")
  expect_match(conditionMessage(err), "usable OS process id", fixed = TRUE)

  # In every failure shape the spawned process was cleaned up and only the
  # read-only identity request reached the endpoint.
  for (ws in rec$websockets) {
    expect_identical(ws$methods, "SystemInfo.getProcessInfo")
  }
})

test_that("chromote_browser_pid_from_process_info() parses synthetic process lists", {
  ok <- list(
    processInfo = list(list(type = "browser", id = 8805, cpuTime = 0.6))
  )
  expect_identical(chromote_browser_pid_from_process_info(ok), 8805)

  # A newer-schema osProcessId field wins over id.
  new_schema <- list(
    processInfo = list(list(
      type = "browser",
      osProcessId = 4242,
      id = 1,
      cpuTime = 0
    ))
  )
  expect_identical(chromote_browser_pid_from_process_info(new_schema), 4242)

  # Non-browser entries are ignored.
  mixed <- list(
    processInfo = list(
      list(type = "renderer", id = 2, cpuTime = 0),
      list(type = "browser", id = 3, cpuTime = 0),
      list(type = "GPU", id = 4, cpuTime = 0)
    )
  )
  expect_identical(chromote_browser_pid_from_process_info(mixed), 3)

  expect_match(
    chromote_browser_pid_from_process_info(list(processInfo = NULL)),
    "process list",
    fixed = TRUE
  )
  expect_match(
    chromote_browser_pid_from_process_info(list(processInfo = list())),
    "browser process entry",
    fixed = TRUE
  )
  expect_match(
    chromote_browser_pid_from_process_info(list(
      processInfo = list(
        list(type = "browser", id = 1, cpuTime = 0),
        list(type = "browser", id = 2, cpuTime = 0)
      )
    )),
    "2 browser process entries",
    fixed = TRUE
  )
  expect_match(
    chromote_browser_pid_from_process_info(list(
      processInfo = list(list(type = "browser"))
    )),
    "usable OS process id",
    fixed = TRUE
  )
  expect_match(
    chromote_browser_pid_from_process_info(list(
      processInfo = list(list(type = "browser", id = 0))
    )),
    "usable OS process id",
    fixed = TRUE
  )
  expect_match(
    chromote_browser_pid_from_process_info(list(
      processInfo = list(list(type = "browser", id = "7"))
    )),
    "usable OS process id",
    fixed = TRUE
  )
})

test_that("a real local browser's CDP browser pid matches the spawned process", {
  skip_if_no_chromote()

  b <- Chromote$new()
  withr::defer(b$close())

  expected <- b$get_browser()$get_process()$get_pid()
  result <- b$SystemInfo$getProcessInfo(wait_ = TRUE)
  observed <- chromote_browser_pid_from_process_info(result)

  expect_type(observed, "double")
  expect_equal(observed, as.numeric(expected))
})

# Single-session mode ------------------------------------------------------

# In single-session mode the session's own connection is a page target, which
# (like real Chrome) refuses SystemInfo.getProcessInfo. Ownership must be
# verified over a separate browser-target connection.
page_target_ws <- function(index) {
  fake_websocket(respond = function(method, params, id) {
    if (identical(method, "SystemInfo.getProcessInfo")) {
      fake_cdp_error(
        "SystemInfo.getProcessInfo is only supported on the browser target"
      )
    }
  })
}

test_that("page_target_ws_url() picks the first page that can be connected to", {
  targets <- data.frame(
    type = c("browser_ui", "service_worker", "page", "page"),
    webSocketDebuggerUrl = c("ws://ui", "ws://worker", NA, "ws://page-2")
  )
  expect_identical(page_target_ws_url(targets), "ws://page-2")
})

test_that("page_target_ws_url() errors clearly without a usable page", {
  expect_error(
    page_target_ws_url(data.frame(
      type = "service_worker",
      webSocketDebuggerUrl = "ws://worker"
    )),
    class = "chromote_error_no_page_target"
  )
  expect_error(
    page_target_ws_url(data.frame(
      type = "page",
      webSocketDebuggerUrl = NA_character_
    )),
    class = "chromote_error_no_page_target"
  )
  # `/json` with no targets at all parses to an empty list.
  expect_error(
    page_target_ws_url(list()),
    class = "chromote_error_no_page_target"
  )
})

test_that("single-session mode connects to the page and verifies over the browser target", {
  rec <- local_fake_local_chrome(
    ws_fn = function(index) {
      if (index == 1L) page_target_ws(index) else fake_websocket()
    }
  )

  b <- Chromote$new(multi_session = FALSE)

  expect_length(rec$websockets, 2)
  page <- rec$websockets[[1]]
  verification <- rec$websockets[[2]]

  # The session connection is the page target, and was sent no commands
  # during initialization.
  expect_match(page$urls, "/devtools/page/page$")
  expect_identical(page$methods, character())
  expect_identical(page$closed, 0L)

  # Identity came from a separate browser-target connection, closed after use.
  expect_match(verification$urls, "/devtools/browser/")
  expect_identical(verification$methods, "SystemInfo.getProcessInfo")
  expect_identical(verification$closed, 1L)

  # The attempt succeeded and kept the process alive.
  proc <- rec$processes[[1]]
  expect_true(proc$alive)
  expect_identical(fake_process_actions(proc), character())
  expect_identical(b$get_browser()$get_process(), proc$process)
})

test_that("single-session mode rejects a foreign browser and closes the verification connection", {
  rec <- local_fake_local_chrome(
    ws_fn = function(index) {
      if (index %% 2L == 1L) {
        page_target_ws(index)
      } else {
        fake_websocket(respond = default_cdp_responder(pid = 99999))
      }
    }
  )
  # 99999 is outside the fake process's tree.
  local_mocked_bindings(
    pid_is_descendant = function(...) FALSE,
    .package = "chromote"
  )

  expect_error(
    Chromote$new(multi_session = FALSE),
    class = "error_no_available_port"
  )

  expect_length(rec$processes, 10)
  for (proc in rec$processes) {
    expect_false(proc$alive)
  }
  for (ws in rec$websockets) {
    expect_identical(ws$closed, 1L)
    # Neither connection was ever sent a controlling command.
    expect_true(all(ws$methods %in% "SystemInfo.getProcessInfo"))
  }
})

test_that("single-session mode fails ownership when the browser target never answers", {
  withr::local_options(chromote.timeout.connect = 1)
  rec <- local_fake_local_chrome(
    process_fn = function(args, index) fake_process(args, listening = TRUE),
    ws_fn = function(index) {
      if (index %% 2L == 1L) {
        page_target_ws(index)
      } else {
        fake_websocket(respond = NULL)
      }
    }
  )

  err <- tryCatch(Chromote$new(multi_session = FALSE), error = identity)

  expect_s3_class(err, "error_no_available_port")
  expect_s3_class(err$parent, "chromote_error_browser_ownership")
  expect_s3_class(err$parent$parent, "chromote_error_timeout")
  for (proc in rec$processes) {
    expect_false(proc$alive)
  }
  for (ws in rec$websockets) {
    expect_identical(ws$closed, 1L)
  }
})

test_that("a real local browser works in single-session mode", {
  skip_if_no_chromote()

  b <- Chromote$new(multi_session = FALSE)
  withr::defer(b$close())

  expect_s3_class(b, "Chromote")
  expect_true(b$get_browser()$get_process()$is_alive())
})
