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
  expect_identical(rec$websockets[[1]]$sent, character())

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
    chrome_port_has_listener = function(port) {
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
  expect_identical(rec$websockets[[1]]$sent, character())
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
      if (index <= 2) stop("protocol fetch failed")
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
    expect_identical(fake_process_actions(rec$processes[[i]]), c("SIGTERM", "wait", "wait"))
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
  expect_identical(fake_process_actions(rec$processes[[1]]), c("SIGTERM", "wait", "wait"))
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
