# Deterministic fakes for the local launch-attempt lifecycle. Nothing here
# starts a browser: processx's `process`, the DevTools endpoint probe, the
# WebSocket and the protocol download are all replaced, and every interaction
# is recorded so tests can assert on what was signaled, reaped and closed.

# A stand-in for a `processx::process`. `calls` records every method call in
# order. `alive` is the current state; `term_exits` controls whether SIGTERM
# stops the process (otherwise only `kill()` does). `error_logs` is what the
# browser "wrote" to stderr, and `listening` adds the line Chrome prints once
# its DevTools endpoint is up.
fake_process <- function(
  args = character(),
  alive = TRUE,
  term_exits = TRUE,
  error_logs = character(),
  stdout_logs = character(),
  listening = FALSE,
  port = fake_process_port(args),
  pid = 12345L
) {
  state <- new.env(parent = emptyenv())
  state$alive <- alive
  state$calls <- character()
  state$args <- args
  state$port <- port
  state$pid <- pid

  error_file <- tempfile("fake-chrome-stderr-")
  output_file <- tempfile("fake-chrome-stdout-")
  writeLines(
    c(
      error_logs,
      if (listening && !is.na(port)) {
        sprintf(
          "DevTools listening on ws://127.0.0.1:%d/devtools/browser/x",
          port
        )
      }
    ),
    error_file
  )
  writeLines(stdout_logs, output_file)

  record <- function(name) state$calls <- c(state$calls, name)

  state$process <- list(
    is_alive = function() {
      record("is_alive")
      state$alive
    },
    signal = function(signal) {
      record(if (identical(signal, tools::SIGTERM)) "SIGTERM" else "signal")
      if (term_exits) {
        state$alive <- FALSE
      }
      invisible(TRUE)
    },
    kill = function(...) {
      record("kill")
      state$alive <- FALSE
      invisible(TRUE)
    },
    wait = function(timeout = -1) {
      record("wait")
      invisible(!state$alive)
    },
    get_pid = function() state$pid,
    get_cmdline = function() c("/fake/chrome", state$args),
    get_error_file = function() error_file,
    get_output_file = function() output_file
  )
  state
}

fake_process_port <- function(args) {
  arg <- grep("^--remote-debugging-port=", args, value = TRUE)
  if (length(arg) == 0) NA_integer_ else as.integer(sub(".*=", "", arg))
}

# The calls that would stop or reap a process, i.e. everything but liveness
# checks.
fake_process_actions <- function(state) {
  state$calls[state$calls != "is_alive"]
}

# A stand-in for `websocket::WebSocket`. Sent messages are recorded so tests
# can assert that no CDP command (such as `Browser.close`) was sent.
#
# `respond` maps a received CDP command to its fake result. It is called as
# `respond(method, params, id)` and returns:
# * a list: delivered to chromote as the command's `result` payload;
# * a `fake_cdp_error()`: delivered as a CDP error response;
# * NULL: no response is ever delivered (the command is left unanswered, e.g.
#   to drive chromote's own command timeout).
#
# The default answers `SystemInfo.getProcessInfo` with the browser process id
# used by `fake_process()` (matching pids, so the ownership check passes).
# Other commands are left unanswered by default.
fake_cdp_error <- function(message, code = -32601L) {
  structure(list(message = message, code = code), class = "fake_cdp_error")
}

default_cdp_responder <- function(pid = 12345) {
  function(method, params, id) {
    if (identical(method, "SystemInfo.getProcessInfo")) {
      list(processInfo = list(list(type = "browser", id = pid, cpuTime = 0)))
    }
  }
}

fake_websocket <- function(
  open = TRUE,
  connect_error = NULL,
  respond = default_cdp_responder()
) {
  # Callers often compute these from a per-attempt index; fix them now.
  force(open)
  force(connect_error)
  force(respond)
  state <- new.env(parent = emptyenv())
  state$ready <- 0L
  state$on_open <- NULL
  state$on_message <- NULL
  # The loop chromote's promises run on: the fake is created inside
  # `with_loop(private$child_loop, ...)`, so that is the current loop here.
  state$loop <- later::current_loop()
  state$sent <- character()
  state$methods <- character()
  state$closed <- 0L
  state$urls <- character()

  deliver_response <- function(msg) {
    if (is.null(respond)) {
      return()
    }
    res <- respond(msg$method, msg$params, msg$id)
    if (is.null(res)) {
      return()
    }
    payload <- if (inherits(res, "fake_cdp_error")) {
      list(id = msg$id, error = list(code = res$code, message = res$message))
    } else {
      list(id = msg$id, result = res)
    }
    json <- jsonlite::toJSON(payload, auto_unbox = TRUE, null = "null")
    later::later(
      function() {
        if (!is.null(state$on_message)) state$on_message(list(data = json))
      },
      loop = state$loop
    )
  }

  state$ws <- list(
    onMessage = function(callback) {
      state$on_message <- callback
      invisible()
    },
    onOpen = function(callback) {
      state$on_open <- callback
      if (state$ready == 1L) {
        callback(list())
      }
      invisible()
    },
    onClose = function(callback) invisible(),
    onError = function(callback) invisible(),
    connect = function() {
      if (!is.null(connect_error)) {
        stop(connect_error)
      }
      if (open) {
        state$ready <- 1L
        if (!is.null(state$on_open)) state$on_open(list())
      }
      invisible()
    },
    send = function(txt) {
      state$sent <- c(state$sent, txt)
      msg <- jsonlite::fromJSON(txt, simplifyVector = FALSE)
      state$methods <- c(state$methods, msg$method)
      deliver_response(msg)
      invisible()
    },
    readyState = function() state$ready,
    close = function() {
      state$closed <- state$closed + 1L
      state$ready <- 3L
      invisible()
    }
  )
  state
}

# The smallest protocol that satisfies `Chromote` initialization and keeps the
# default listener registration working. `system_info = FALSE` produces a spec
# without the SystemInfo domain, so the ownership check finds the identity
# method unavailable.
fake_protocol_spec <- function(system_info = TRUE) {
  domains <- list(
    list(
      domain = "Target",
      events = list(list(name = "detachedFromTarget"))
    ),
    list(
      domain = "Browser",
      commands = list(list(name = "close"))
    )
  )
  if (system_info) {
    domains <- c(
      domains,
      list(
        list(
          domain = "SystemInfo",
          commands = list(list(name = "getProcessInfo"))
        )
      )
    )
  }
  list(domains = domains)
}

# Installs fakes for everything a local `Chromote$new()` touches and returns a
# recorder.
#
# * `process_fn(args, index)` returns a `fake_process()` state for the nth spawn
#   (default: a live process with pid 12345 that serves its DevTools endpoint).
# * `ws_fn(index)` returns a `fake_websocket()` state for the nth WebSocket.
# * `protocol_fn(index)` is called for the nth protocol fetch and may error.
#
# The port-listener preflight is mocked to report every candidate as free;
local_fake_local_chrome <- function(
  process_fn = function(args, index) fake_process(args, listening = TRUE),
  ws_fn = function(index) fake_websocket(),
  protocol_fn = function(index) fake_protocol_spec(),
  .env = parent.frame()
) {
  rec <- new.env(parent = emptyenv())
  rec$processes <- list()
  rec$spawn_args <- list()
  rec$websockets <- list()
  rec$protocol_fetches <- 0L

  fake_process_class <- list(
    new = function(command, args, ...) {
      rec$spawn_args[[length(rec$spawn_args) + 1L]] <- args
      state <- process_fn(args, length(rec$spawn_args))
      rec$processes[[length(rec$processes) + 1L]] <- state
      state$process
    }
  )

  testthat::local_mocked_bindings(
    process = fake_process_class,
    port_has_listener = function(port) FALSE,
    chrome_protocol_endpoint_ready = function(port, timeout) TRUE,
    fromJSON = function(txt, ...) {
      # Only the DevTools endpoint fetches (`/json/version`, `/json`) pass a
      # URL, which the fake answers with a debugger URL on the same port.
      # Protocol fetches and WebSocket payloads go through `from_json()`.
      if (grepl("^\\s*[{[]", txt)) {
        return(jsonlite::fromJSON(txt, ...))
      }
      port <- sub(".*127\\.0\\.0\\.1:([0-9]+).*", "\\1", txt)
      if (grepl("/json$", txt)) {
        # The target list, as `fromJSON()` simplifies it: browser UI and
        # service worker targets sit alongside the page.
        return(data.frame(
          type = c("browser_ui", "service_worker", "page"),
          webSocketDebuggerUrl = sprintf(
            "ws://127.0.0.1:%s/devtools/page/%s",
            port,
            c("ui", "worker", "page")
          )
        ))
      }
      list(
        webSocketDebuggerUrl = sprintf(
          "ws://127.0.0.1:%s/devtools/browser/x",
          port
        )
      )
    },
    from_json = function(txt) {
      # WebSocket message payloads are JSON text; the only URL passed to
      # `from_json()` is the protocol fetch.
      if (grepl("^\\s*[{[]", txt)) {
        return(jsonlite::fromJSON(txt, simplifyVector = FALSE))
      }
      rec$protocol_fetches <- rec$protocol_fetches + 1L
      protocol_fn(rec$protocol_fetches)
    },
    WebSocket = list(
      new = function(url, ...) {
        state <- ws_fn(length(rec$websockets) + 1L)
        state$urls <- url
        rec$websockets[[length(rec$websockets) + 1L]] <- state
        state$ws
      }
    ),
    .package = "chromote",
    .env = .env
  )
  withr::local_envvar(CHROMOTE_CHROME = "/fake/chrome", .local_envir = .env)

  rec
}

# Ports passed to `--remote-debugging-port` across recorded spawns.
fake_spawn_ports <- function(rec) {
  vapply(rec$spawn_args, fake_process_port, integer(1))
}

# A supplied local browser wrapping a fake process, for `Chromote$new(browser =)`.
FakeLocalBrowser <- R6::R6Class(
  "FakeLocalBrowser",
  inherit = Browser,
  public = list(
    initialize = function(process_state, port = 9222L) {
      private$host <- "127.0.0.1"
      private$port <- port
      private$process <- process_state$process
    }
  )
)
