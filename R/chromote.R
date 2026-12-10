#' Chromote class
#'
#' @description
#' A `Chromote` object represents the browser as a whole, and it can have
#' multiple _targets_, which each represent a browser tab. In the Chrome
#' DevTools Protocol, each target can have one or more debugging _sessions_ to
#' control it. A `ChromoteSession` object represents a single _session_.
#'
#' A `Chromote` object can have any number of `ChromoteSession` objects as
#' children. It is not necessary to create a `Chromote` object manually. You can
#' simply call:
#' ```r
#' b <- ChromoteSession$new()
#' ```
#' and it will automatically create a `Chromote` object if one has not already
#' been created. The \pkg{chromote} package will then designate that `Chromote`
#' object as the _default_ `Chromote` object for the package, so that any future
#' calls to `ChromoteSession$new()` will automatically use the same `Chromote`.
#' This is so that it doesn't start a new browser for every `ChromoteSession`
#' object that is created.
#' @export
Chromote <- R6Class(
  "Chromote",
  lock_objects = FALSE,
  cloneable = FALSE,
  public = list(
    #' @param browser A [`Browser`] object
    #' @param multi_session Should multiple sessions be allowed?
    #' @param auto_events If `TRUE`, enable automatic event enabling/disabling;
    #'   if `FALSE`, disable automatic event enabling/disabling.
    initialize = function(
      browser = Chrome$new(),
      multi_session = TRUE,
      auto_events = TRUE
    ) {
      self$default_timeout <- chromote_timeout("command")

      private$auto_events <- auto_events
      private$multi_session <- multi_session

      if (missing(browser)) {
        # Default local browser: the launch and the initial connection form one
        # attempt per candidate port, so a failure anywhere in between cleans
        # up the process this attempt spawned before the next port is tried.
        path <- find_chrome()
        if (is.null(path)) {
          stop("Invalid path to Chrome")
        }
        args <- get_chrome_args()

        with_random_port(function(port) {
          attempt <- chrome_attempt_new()
          with_chrome_attempt(attempt, {
            res <- launch_chrome_impl(path, args, port, attempt)
            browser <- ChromeLaunched$new(path, res)
            private$initialize_attempt(browser, attempt)
          })
          TRUE
        })
      } else {
        # A supplied browser is a single attempt. It was not launched here, so
        # there is no process-creation loop, and a remote browser is never
        # registered for process cleanup.
        attempt <- chrome_attempt_new()
        if (browser$is_local()) {
          chrome_attempt_register_process(attempt, browser$get_process())
        }
        with_chrome_attempt(
          attempt,
          private$initialize_attempt(browser, attempt)
        )
      }
    },

    #' @description Re-connect the websocket to the browser. The Chrome browser
    #'   automatically closes websockets when your computer goes to sleep;
    #'   you can use this to bring it back to life with a new connection.
    #' @param multi_session Should multiple sessions be allowed?
    #' @param wait_ If `FALSE`, return a promise; if `TRUE` wait until
    #'   connection is complete.
    connect = function(multi_session = TRUE, wait_ = TRUE) {
      if (multi_session) {
        ws_url <- fromJSON(self$url("/json/version"))$webSocketDebuggerUrl
      } else {
        # `/json` lists every target (pages, iframes, service workers, browser
        # UI, ...); single-session mode talks to one page.
        ws_url <- page_target_ws_url(fromJSON(self$url("/json")))
      }

      with_loop(private$child_loop, {
        private$ws <- WebSocket$new(ws_url, autoConnect = FALSE)

        if (!is.null(private$attempt)) {
          chrome_attempt_register_ws(private$attempt, private$ws)
        }

        private$ws$onMessage(private$on_message)

        # Allow some time to connect to the browser; configurable via the
        # `chromote.timeout.connect` / `chromote.timeout` options.

        connect_timeout <- chromote_timeout("connect")

        # TODO: The extra promise_resolve()$then() wrapper is currently
        # necessary because promise_timeout needs to be run _within_ a
        # synchronize() call (which $wait_for(), down below, does). If we call
        # promise_timeout() directly here, then it will error out because
        # there isn't a current interrupt domain. Hopefully we can remove this
        # delay and extra wrapper stuff.
        p <- promise_resolve(TRUE)$then(function(value) {
          promise_timeout(
            promise(function(resolve, reject) {
              private$ws$onOpen(resolve)
            }),
            timeout = connect_timeout,
            timeout_message = paste0(
              "Chromote: timed out waiting for WebSocket connection to browser. ",
              "Use `options(chromote.timeout.connect = <larger value>)` ",
              "to increase the timeout."
            ),
            timeout_class = chromote_error_class("connect_timeout", "timeout")
          )
        })

        private$ws$connect()
      })

      if (wait_) {
        invisible(self$wait_for(p))
      } else {
        p
      }
    },

    #' @description Display the current session in the `browser`
    #'
    #' If a [`Chrome`] browser is being used, this method will open a new tab
    #' using your [`Chrome`] browser. When not using a [`Chrome`] browser, set
    #' `options(browser=)` to change the default behavior of [`browseURL()`].
    view = function() {
      browse_url(path = NULL, self)
    },

    #' @description
    #' `auto_events` value.
    #'
    #' For internal use only.
    get_auto_events = function() {
      private$auto_events
    },

    #' @description
    #' Set or retrieve the `enable` command arguments for a domain. These
    #' arguments are used for the `enable` command that is called for a domain,
    #' e.g. `Fetch$enable()`, when accessing an event method.
    #'
    #' @param domain A command domain, e.g. `"Fetch"`.
    #' @param ... Arguments to use for auto-events for the domain. If not
    #'   provided, returns the argument values currently in place for the
    #'   domain. Use `NULL` to clear the enable arguments for a domain.
    auto_events_enable_args = function(domain, ...) {
      dots <- dots_list(..., .named = TRUE)

      if (length(dots) == 0) {
        return(get_auto_events_enable_args(private, domain, self$parent))
      }

      set_auto_events_enable_args(self, private, domain, dots)
    },

    # =========================================================================
    # Event loop, promises, and synchronization
    # =========================================================================

    #' @description Local \pkg{later} loop.
    #'
    #' For expert async usage only.
    get_child_loop = function() {
      private$child_loop
    },

    # This runs the child loop until the promise is resolved.
    #' @description Wait until the promise resolves
    #'
    #' Blocks the R session until the promise (`p`) is resolved. The loop from
    #' `$get_child_loop()` will only advance just far enough for the promise to
    #' resolve.
    #' @param p A promise to resolve.
    wait_for = function(p) {
      if (!is.promise(p)) {
        stop("wait_for requires a promise object.")
      }

      synchronize(p, loop = private$child_loop)
    },

    # =========================================================================
    # Session management
    # =========================================================================

    #' @description Create a new tab / window
    #'
    #' @param width,height Width and height of the new window.
    #' @param targetId
    #'   [Target](https://chromedevtools.github.io/devtools-protocol/tot/Target/)
    #'   ID of an existing target to attach to. When a `targetId` is provided, the
    #'   `width` and `height` arguments are ignored. If NULL (the default) a new
    #'   target is created and attached to, and the `width` and `height`
    #'   arguments determine its viewport size.
    #' @param wait_ If `FALSE`, return a [promises::promise()] of a new
    #'   `ChromoteSession` object. Otherwise, block during initialization, and
    #'   return a `ChromoteSession` object directly.
    new_session = function(
      width = 992,
      height = 1323,
      targetId = NULL,
      wait_ = TRUE
    ) {
      self$check_active()
      create_session(
        chromote = self,
        width = width,
        height = height,
        targetId = targetId,
        wait_ = wait_
      )
    },

    #' @description Retrieve all [`ChromoteSession`] objects
    #' @return A list of `ChromoteSession` objects
    get_sessions = function() {
      private$sessions
    },

    #' @description Register [`ChromoteSession`] object
    #' @param session A `ChromoteSession` object
    #'
    #' For internal use only.
    register_session = function(session) {
      private$sessions[[session$get_session_id()]] <- session
    },

    # =========================================================================
    # Commands and events
    # =========================================================================

    #' @description
    #' Send command through Chrome DevTools Protocol.
    #'
    #' For expert use only.
    #' @param msg A JSON-serializable list containing `method`, and `params`.
    #' @param callback Method to run when the command finishes successfully.
    #' @param error Method to run if an error occurs.
    #' @param timeout Number of milliseconds for Chrome DevTools Protocol
    #' execute a method.
    #' @param sessionId Determines which [`ChromoteSession`] with the
    #' corresponding to send the command to.
    send_command = function(
      msg,
      callback = NULL,
      error = NULL,
      timeout = NULL,
      sessionId = NULL
    ) {
      self$check_active()

      private$last_msg_id <- private$last_msg_id + 1
      msg$id <- private$last_msg_id

      if (!is.null(sessionId)) {
        msg$sessionId <- sessionId
      }

      p <- promise(function(resolve, reject) {
        msg_json <- toJSON(msg, auto_unbox = TRUE)
        private$ws$send(msg_json)
        self$debug_log("SEND ", msg_json)
        # One of these callbacks will be invoked when a message arrives with a
        # matching id.
        private$add_command_callback(msg$id, resolve, reject)
      })

      p <- p$catch(function(e) {
        msg <- e$message
        code <- e$code
        data <- e$data
        header <- c(
          "{msg} [{code}]",
          "i" = if (rlang::is_string(data)) "{data}"
        )
        cli::cli_abort(
          header,
          class = chromote_error_class("command"),
          call = NULL,
          code = e$code,
          data = e$data
        )
      })

      if (!is.null(timeout) && !is.infinite(timeout)) {
        p <- promise_timeout(
          p,
          timeout,
          loop = private$child_loop,
          timeout_message = paste0(
            "Chromote: timed out waiting for response to command ",
            msg$method
          ),
          timeout_class = chromote_error_class("command_timeout", "timeout")
        )
      }

      if (!is.null(callback)) {
        p <- p$then(onFulfilled = callback, onRejected = error)
      }

      p <- p$finally(function() private$remove_command_callback(msg$id))

      p
    },

    #' @description
    #' Immediately call all event callback methods.
    #'
    #' For internal use only.
    #' @param event A single event string
    #' @param params A list of parameters to pass to the event callback methods.
    invoke_event_callbacks = function(event, params) {
      private$event_manager$invoke_event_callbacks(event, params)
    },

    # =========================================================================
    # Debugging
    # =========================================================================

    #' @description Enable or disable message debugging
    #'
    #' If enabled, R will print out the
    # JSON messages that are sent and received. If called with no value, this
    # method will print out the current debugging state.
    #' @param value If `TRUE`, enable debugging. If `FALSE`, disable debugging.
    debug_messages = function(value = NULL) {
      if (is.null(value)) {
        return(private$debug_messages_)
      }

      if (!(identical(value, TRUE) || identical(value, FALSE))) {
        stop("value must be TRUE or FALSE")
      }

      private$debug_messages_ <- value
    },

    #' @description
    #' Submit debug log message
    #'
    #' ## Examples
    #'
    #' ```r
    #' b <- ChromoteSession$new()
    #' b$parent$debug_messages(TRUE)
    #' b$Page$navigate("https://www.r-project.org/")
    #' #> SEND {"method":"Page.navigate","params":{"url":"https://www.r-project.org/"}| __truncated__}
    #' # Turn off debug messages
    #' b$parent$debug_messages(FALSE)
    #' ```
    #'
    #' @param ... Arguments pasted together with `paste0(..., collapse = "")`.
    debug_log = function(...) {
      txt <- truncate(paste0(..., collapse = ""), 1000)
      if (private$debug_messages_) {
        message(txt)
      }
    },

    # =========================================================================
    # Misc utility functions
    # =========================================================================

    #' @description Create url for a given path
    #' @param path A path string to append to the host and port
    url = function(path = NULL) {
      if (!is.null(path) && substr(path, 1, 1) != "/") {
        stop('path must be NULL or a string that starts with "/"')
      }
      paste0(
        "http://",
        private$browser$get_host(),
        ":",
        private$browser$get_port(),
        path
      )
    },

    #' @description
    #' Is there an active websocket connection to the browser process?
    is_active = function() {
      self$is_alive() && private$ws$readyState() %in% c(0L, 1L)
    },

    #' @description
    #' Is the underlying browser process running?
    is_alive = function() {
      private$browser$is_alive()
    },

    #' @description Check that a chromote instance is active and alive.
    #'  Will automatically reconnect if browser process is alive, but
    #'  there's no active web socket connection.
    check_active = function() {
      if (!self$is_alive()) {
        stop("Chromote has been closed.")
      }

      if (!self$is_active()) {
        inform(
          c(
            "!" = "Reconnecting to chrome process.",
            i = "All active sessions will be need to be respawned."
          )
        )
        self$connect()

        # Mark all sessions as closed
        for (session in private$sessions) {
          session$mark_closed(FALSE)
        }
        private$sessions <- list()
      }
      invisible(self)
    },

    #' @description Retrieve [`Browser`]` object
    #'
    get_browser = function() {
      private$browser
    },

    #' @description Close the [`Browser`] object
    #' @param wait If an integer, waits a number of seconds for the process to
    #'   exit, killing the process if it takes longer than `wait` seconds to
    #'   close. Use `wait = TRUE` to wait for 10 seconds, or `wait = FALSE` to
    #'   close the connection without waiting for the process to exit. Only
    #'   applies when Chromote is connected to a local process.
    close = function(wait = TRUE) {
      if (!isFALSE(wait)) {
        if (isTRUE(wait)) {
          wait <- 10
        }
        check_number_whole(wait, min = 0)
      }

      is_local <- private$browser$is_local()

      if (!is_local || !self$is_alive()) {
        # For remote connections or cases where the process is already closed,
        # we just close the websocket. Note that we skip $is_active() because it
        # requires $is_alive().
        if (private$ws$readyState() %in% c(0L, 1L)) {
          private$ws$close()
        }
        return(invisible())
      }

      # close the browser nicely, immediately close websocket
      self$Browser$close(wait_ = FALSE)
      try(private$ws$close(), silent = TRUE)

      if (!isFALSE(wait)) {
        # or close it forcefully if it takes too long
        tryCatch(
          {
            private$browser$get_process()$wait(timeout = wait * 1000)
            if (private$browser$get_process()$is_alive()) {
              stop("shut it down") # ignored, used to escalate
            }
          },
          error = function(err) {
            try(private$ws$close(), silent = TRUE)
            private$browser$close(wait = 1)
          }
        )
      }

      invisible()
    },

    #' @description Summarise the current state of the object.
    #' @param verbose The print method defaults to a brief summary
    #'   of the most important debugging info; use `verbose = TRUE` tp
    #'   see the complex R6 object.
    #' @param ... Passed on to `format()` when `verbose` = TRUE
    print = function(..., verbose = FALSE) {
      if (verbose) {
        cat(format(self, ...), sep = "\n")
      } else {
        if (self$is_active()) {
          state <- "active + alive"
        } else if (self$is_alive()) {
          state <- "alive"
        } else {
          state <- "closed"
        }

        ps <- self$get_browser()$get_process()

        cat_line("<Chromote> (", state, ")")
        if (self$is_alive()) {
          cat_line("  URL:  ", self$url())
          cat_line("  PID:  ", ps$get_pid())
          cat_line("  Path: ", ps$get_cmdline()[[1]])
        }
      }
      invisible(self)
    },

    #' @field default_timeout Default timeout in seconds for \pkg{chromote} to
    #'   wait for a Chrome DevTools Protocol response. Initialized from the
    #'   `chromote.timeout.command` option (which falls back to
    #'   `chromote.timeout`); can be set on the object to override the option.
    default_timeout = 10,
    #' @field protocol Dynamic protocol implementation. For expert use only!
    protocol = NULL
  ),

  private = list(
    browser = NULL,
    ws = NULL,

    # =========================================================================
    # Initialization attempts
    # =========================================================================

    # The attempt (see `chrome_attempt_new()`) currently initializing, if any.
    attempt = NULL,

    # Runs the whole initial connection for `browser` under `attempt`, from a
    # clean slate. The caller owns the attempt guard; this disarms it as its
    # final step, once the connection and verification have succeeded. Any
    # earlier error leaves the attempt armed so the guard cleans it up.
    initialize_attempt = function(browser, attempt) {
      private$attempt <- attempt
      on.exit(private$attempt <- NULL, add = TRUE)

      # Reset everything a previous failed attempt may have left behind.
      private$browser <- browser
      private$ws <- NULL
      private$last_msg_id <- 0
      private$command_callbacks <- fastmap()
      private$event_manager <- NULL
      private$sessions <- list()
      private$child_loop <- create_loop(parent = current_loop())
      chrome_attempt_register_loop(attempt, private$child_loop)

      p <- self$connect(multi_session = private$multi_session, wait_ = FALSE)

      # Populate methods while the connection is being established.
      protocol_spec <- from_json(self$url("/json/protocol"))
      self$protocol <- process_protocol(protocol_spec, self$.__enclos_env__)
      # self$protocol is a list of domains, each of which is a list of
      # methods. Graft the entries from self$protocol onto self
      list2env(self$protocol, self)

      private$event_manager <- EventManager$new(self)

      self$wait_for(p)

      private$verify_attempt(attempt)

      private$register_default_event_listeners()

      # Only now is the attempt complete, so only now is `protocol` fixed.
      lockBinding("protocol", self)
      chrome_attempt_disarm(attempt)
      invisible(self)
    },

    # Hook that runs after the initial handshake and before the attempt is
    # accepted. For a local browser it proves that the endpoint belongs to the
    # OS process chromote launched, using a single read-only
    # SystemInfo.getProcessInfo request. This is the only command allowed
    # before ownership is established, so an error here fails the attempt:
    # the attempt guard closes chromote's own WebSocket and reaps its own
    # process, and never sends a controlling command to the endpoint. Remote
    # browsers have no spawned process to compare against and skip the check.
    verify_attempt = function(attempt) {
      if (!private$browser$is_local()) {
        return(invisible(TRUE))
      }

      expected_pid <- private$browser$get_process()$get_pid()

      result <- tryCatch(
        if (private$multi_session) {
          private$request_process_info()
        } else {
          # The session's own connection is a page target, which does not
          # support SystemInfo.getProcessInfo, so ask the browser target
          # directly.
          private$request_process_info_from_browser_target()
        },
        error = identity
      )

      if (inherits(result, "error")) {
        chromote_ownership_error(
          problem = "the read-only identity request SystemInfo.getProcessInfo failed.",
          expected_pid = expected_pid,
          parent = result
        )
      }

      observed_pid <- chromote_browser_pid_from_process_info(result)

      if (is.character(observed_pid)) {
        # The result does not identify exactly one usable browser process.
        chromote_ownership_error(
          problem = observed_pid,
          expected_pid = expected_pid
        )
      }

      # An exact match is the common case and never touches `ps`. A launcher
      # such as xvfb-run starts the browser as a descendant of the process
      # chromote spawned, so a different pid is still owned when it belongs to
      # that process's tree; only a mismatch outside the tree is foreign.
      if (
        observed_pid != as.numeric(expected_pid) &&
          !pid_is_descendant(expected_pid, observed_pid)
      ) {
        chromote_ownership_error(
          problem = paste(
            "the endpoint's browser process is not the process chromote launched."
          ),
          expected_pid = expected_pid,
          observed_pid = observed_pid
        )
      }

      invisible(TRUE)
    },

    # Sends SystemInfo.getProcessInfo over the session's own connection, which
    # is a browser target in multi-session mode.
    request_process_info = function() {
      # Like connect(), the request runs in the child loop's context so the
      # response's promise callbacks are scheduled on the loop that wait_for()
      # runs.
      with_loop(private$child_loop, {
        # Read availability from the attempt's own freshly fetched protocol,
        # not from the grafted binding: a failed previous attempt's domains
        # are not removed from `self`, so `self$SystemInfo` alone could name
        # a stale method.
        system_info <- self$protocol$SystemInfo
        if (is.null(system_info) || !is.function(system_info$getProcessInfo)) {
          stop(
            "the browser's protocol does not expose SystemInfo.getProcessInfo"
          )
        }
        system_info$getProcessInfo(wait_ = TRUE)
      })
    },

    # Sends the same request over a short-lived connection to the browser
    # target, for sessions whose own connection is a page target. The
    # connection exists only for this one read-only request and is always
    # closed before returning, whether or not the request succeeds.
    request_process_info_from_browser_target = function() {
      ws_url <- fromJSON(self$url("/json/version"))$webSocketDebuggerUrl
      timeout <- chromote_timeout("connect")
      request_id <- 1L

      with_loop(private$child_loop, {
        ws <- WebSocket$new(ws_url, autoConnect = FALSE)
        on.exit(
          try(
            if (ws$readyState() %in% c(0L, 1L)) ws$close(),
            silent = TRUE
          ),
          add = TRUE
        )

        p <- promise_resolve(TRUE)$then(function(value) {
          promise_timeout(
            promise(function(resolve, reject) {
              ws$onMessage(function(event) {
                msg <- from_json(event$data)
                if (!identical(as.integer(msg$id), request_id)) {
                  return()
                }
                if (!is.null(msg$error)) {
                  reject(simpleError(msg$error$message %||% "request failed"))
                } else {
                  resolve(msg$result)
                }
              })
              ws$onClose(function(event) {
                reject(simpleError(
                  "the browser closed the connection before it answered"
                ))
              })
              ws$onOpen(function(event) {
                ws$send(toJSON(
                  list(id = request_id, method = "SystemInfo.getProcessInfo"),
                  auto_unbox = TRUE
                ))
              })
            }),
            timeout = timeout,
            timeout_message = paste0(
              "Chromote: timed out waiting for the browser to identify itself. ",
              "Use `options(chromote.timeout.connect = <larger value>)` ",
              "to increase the timeout."
            ),
            timeout_class = chromote_error_class("connect_timeout", "timeout")
          )
        })

        ws$connect()
        self$wait_for(p)
      })
    },

    # =========================================================================
    # Browser commands
    # =========================================================================
    last_msg_id = 0,
    command_callbacks = NULL,

    add_command_callback = function(id, callback, error) {
      id <- as.character(id)
      private$command_callbacks$set(
        id,
        list(
          callback = callback,
          error = error
        )
      )
    },

    # Invoke the callback for a command (using id).
    invoke_command_callback = function(id, value, error) {
      id <- as.character(id)

      if (!private$command_callbacks$has(id)) {
        return()
      }

      handlers <- private$command_callbacks$get(id)

      if (!is.null(error)) {
        handlers$error(error)
      } else if (!is.null(value)) {
        handlers$callback(value)
      }
    },

    remove_command_callback = function(id) {
      private$command_callbacks$remove(as.character(id))
    },

    # =========================================================================
    # Browser events
    # =========================================================================
    event_manager = NULL,

    register_event_listener = function(event, callback = NULL, timeout = NULL) {
      self$check_active()
      private$event_manager$register_event_listener(event, callback, timeout)
    },

    register_default_event_listeners = function() {
      # When a target is closed, mark the corresponding R session object as
      # closed and remove it from the list of sessions.
      self$protocol$Target$detachedFromTarget(function(msg) {
        sid <- msg$sessionId
        session <- private$sessions[[sid]]
        if (is.null(session)) {
          return()
        }

        private$sessions[[sid]] <- NULL
        session$mark_closed(TRUE)
      })
    },

    # =========================================================================
    # Message handling and dispatch
    # =========================================================================
    debug_messages_ = FALSE,
    debug_message_max_length = 1000,

    on_message = function(msg) {
      self$debug_log("RECV ", msg$data)
      data <- from_json(msg$data)

      if (!is.null(data$method)) {
        # This is an event notification.
        #
        # The reason that the callback is wrapped in later() is to prevent a
        # possible race when a command response and an event notification arrive
        # in the same tick. See issue #1.
        later(function() {
          if (!is.null(data$sessionId)) {
            session <- private$sessions[[data$sessionId]]
          } else {
            session <- self
          }

          session$invoke_event_callbacks(data$method, data$params)
        })
      } else if (!is.null(data$id)) {
        # This is a response to a command.
        private$invoke_command_callback(data$id, data$result, data$error)
      } else {
        message("Don't know how to handle message: ", msg$data)
      }
    },

    # =========================================================================
    # Sessions
    # =========================================================================
    multi_session = NULL,
    sessions = list(),

    # =========================================================================
    # Private event loop for the websocket
    # =========================================================================
    child_loop = NULL
  )
)

# Extract the OS process id of the browser process from a
# `SystemInfo.getProcessInfo` result.
#
# Chromium reports the browser process's OS pid in the `id` field of the
# process entry whose `type` is "browser" (this holds on Chrome 128 and
# current versions alike); newer schemas may name the field `osProcessId`, so
# both are accepted.
#
# Returns the pid as a double, or a character string describing why the result
# does not identify exactly one usable browser process.
chromote_browser_pid_from_process_info <- function(result) {
  processes <- result$processInfo

  if (is.null(processes) || !is.list(processes)) {
    return(
      "the SystemInfo.getProcessInfo result does not include a process list."
    )
  }

  browsers <- processes[vapply(
    processes,
    function(process) identical(process$type, "browser"),
    logical(1)
  )]

  if (length(browsers) == 0L) {
    return(
      "the SystemInfo.getProcessInfo result does not include a browser process entry."
    )
  }

  if (length(browsers) > 1L) {
    return(sprintf(
      "the SystemInfo.getProcessInfo result includes %d browser process entries.",
      length(browsers)
    ))
  }

  browser <- browsers[[1]]
  pid <- browser$osProcessId
  if (is.null(pid)) {
    pid <- browser$id
  }

  if (
    !is.numeric(pid) ||
      length(pid) != 1L ||
      is.na(pid) ||
      pid <= 0
  ) {
    return(
      "the browser process entry does not report a usable OS process id."
    )
  }

  as.numeric(pid)
}

# Whether `observed_pid` is a descendant of `expected_pid`, found by walking
# the process tree with the suggested {ps} package. Only used after the
# endpoint's pid failed to equal the spawned process's pid, so the walk adds
# nothing to the common path.
#
# The walk visits children level by level and stops after `max_depth` levels
# (browser launchers such as xvfb-run are shallow wrappers), so it is bounded
# even for a deep or cyclic process listing. Anything that prevents a
# definite "yes" returns FALSE, which keeps the strict ownership failure: {ps}
# not installed, the expected process gone, or any error while listing
# children.
pid_is_descendant <- function(expected_pid, observed_pid, max_depth = 4L) {
  if (!ps_available()) {
    return(FALSE)
  }

  tryCatch(
    {
      target <- as.integer(observed_pid)
      frontier <- as.integer(expected_pid)
      seen <- frontier

      for (depth in seq_len(max_depth)) {
        children <- unique(unlist(lapply(frontier, process_child_pids)))
        if (target %in% children) {
          return(TRUE)
        }
        frontier <- setdiff(children, seen)
        if (length(frontier) == 0L) {
          break
        }
        seen <- c(seen, frontier)
      }

      FALSE
    },
    error = function(e) FALSE
  )
}

ps_available <- function() {
  requireNamespace("ps", quietly = TRUE)
}

# The WebSocket URL of the page to control from a `/json` target list (as
# parsed by `fromJSON()`: a data frame with one row per target). Targets other
# than pages cannot be driven as a session, and a page another client is
# already attached to has no `webSocketDebuggerUrl`.
page_target_ws_url <- function(targets) {
  urls <- NULL
  if (
    is.data.frame(targets) &&
      all(c("type", "webSocketDebuggerUrl") %in% names(targets))
  ) {
    urls <- targets$webSocketDebuggerUrl[targets$type == "page"]
    urls <- urls[!is.na(urls) & nzchar(urls)]
  }
  if (length(urls) == 0) {
    rlang::abort(
      "The browser does not have a page target that chromote can connect to.",
      class = chromote_error_class("no_page_target")
    )
  }
  urls[[1]]
}

# Pids of the direct children of process `pid`.
process_child_pids <- function(pid) {
  children <- ps::ps_children(ps::ps_handle(pid = pid))
  vapply(children, ps::ps_pid, integer(1))
}

# A retryable ownership-check failure for a local launch attempt. The
# `with_random_port()` loop retries these with a fresh candidate port; no
# `stop_port_search` class is attached on purpose. `problem` says what could
# not be proven; `expected_pid` is the pid of the process chromote launched
# (known for every local attempt) and `observed_pid` the pid the endpoint
# reported, when either is known. `parent` retains the underlying request
# error, if any.
chromote_ownership_error <- function(
  problem,
  expected_pid = NULL,
  observed_pid = NULL,
  parent = NULL
) {
  msg <- sprintf("Browser ownership check failed: %s", problem)
  if (!is.null(expected_pid)) {
    msg <- c(
      msg,
      "i" = sprintf(
        "chromote launched the browser process with pid %s.",
        expected_pid
      )
    )
  }
  if (!is.null(observed_pid)) {
    msg <- c(
      msg,
      "i" = sprintf(
        "The endpoint reports a browser process with pid %s.",
        observed_pid
      )
    )
  }
  msg <- c(
    msg,
    "i" = "chromote will not control or close an endpoint it cannot prove it launched."
  )

  rlang::abort(
    msg,
    class = chromote_error_class("browser_ownership"),
    expected_pid = expected_pid,
    observed_pid = observed_pid,
    parent = parent,
    call = NULL
  )
}

globals$default_chromote <- NULL

#' Default Chromote object
#'
#' Returns the Chromote package's default [Chromote] object. If
#' there is not currently a default `Chromote` object that is active, then
#' one will be created and set as the default.
#'
#' `ChromoteSession$new()` calls this function by default, if the
#' `parent` is not specified. That means that when
#' `ChromoteSession$new()` is called and there is not currently an
#' active default `Chromote` object, then a new `Chromote` object will
#' be created and set as the default.
#' @export
default_chromote_object <- function() {
  if (!has_default_chromote_object()) {
    set_default_chromote_object(Chromote$new())
  }

  globals$default_chromote
}

#' Returns TRUE if there's a default Chromote object and it is active, FALSE
#' otherwise.
#' @rdname default_chromote_object
#' @export
has_default_chromote_object <- function() {
  !is.null(globals$default_chromote) && globals$default_chromote$is_alive()
}

#' @param x A [Chromote] object.
#' @rdname default_chromote_object
#' @export
set_default_chromote_object <- function(x) {
  if (!inherits(x, "Chromote")) {
    stop("x must be a Chromote object.")
  }
  globals$default_chromote <- x
}

cache_value <- function(fn) {
  value <- NULL
  function() {
    if (is.null(value)) {
      value <<- fn()
    }
    value
  }
}
# Detects whether the current process is running inside an OCI-style container,
# such as Docker, Podman, containerd/Kubernetes, LXC or systemd-nspawn. Inspired
# by https://www.npmjs.com/package/is-docker and
# https://www.npmjs.com/package/is-inside-container.
# This should not change over time. Cache it
is_inside_container <- cache_value(function() {
  has_container_marker_file() ||
    has_container_env_var() ||
    cgroup_indicates_container() ||
    mountinfo_indicates_container()
})

# Marker files left behind by container runtimes at the root of the container's
# filesystem. Each helper below takes its input as an argument so it can be
# tested without running inside an actual container.
has_container_marker_file <- function(root = "/") {
  markers <- c(
    ".dockerenv", # Docker
    ".containerenv", # Podman
    file.path("run", ".containerenv"), # Podman
    file.path("run", "systemd", "container") # systemd-nspawn, LXC, Podman
  )
  any(file.exists(file.path(root, markers)))
}

# Environment variables set by container runtimes: Podman and LXC set
# `container`, Kubernetes injects `KUBERNETES_SERVICE_HOST` into every pod.
has_container_env_var <- function(
  container = Sys.getenv("container"),
  kubernetes = Sys.getenv("KUBERNETES_SERVICE_HOST")
) {
  nzchar(container) || nzchar(kubernetes)
}

# Cgroup membership strings. Only reliable with cgroup v1; with cgroup v2 and
# private cgroup namespaces (the Docker default) this reads `0::/`.
cgroup_container_patterns <- "docker|kubepods|containerd|libpod|lxc"
cgroup_indicates_container <- function(
  lines = if (file.exists("/proc/self/cgroup")) {
    readLines("/proc/self/cgroup")
  } else {
    character()
  }
) {
  any(grepl(cgroup_container_patterns, lines))
}

# Per-container directories mounted into the container filesystem by Docker and
# the kubelet. More reliable than the cgroup check on cgroup v2 hosts.
mountinfo_container_patterns <- "/docker/containers/|/kubelet/pods/"
mountinfo_indicates_container <- function(
  lines = if (file.exists("/proc/self/mountinfo")) {
    readLines("/proc/self/mountinfo")
  } else {
    character()
  }
) {
  any(grepl(mountinfo_container_patterns, lines))
}

# Chrome refuses to run as root without --no-sandbox, whatever the container
# runtime, so this is the strongest single signal for containerized setups.
is_root_user <- function() {
  identical(effective_user(), "root")
}

effective_user <- function() {
  Sys.info()[["effective_user"]]
}

chrome_disable_sandbox <- function() {
  option <- getOption("chromote.disable_sandbox")
  if (!is.null(option)) {
    return(normalize_chrome_disable_sandbox(option))
  }

  env <- Sys.getenv("CHROMOTE_DISABLE_SANDBOX", unset = "")
  if (!nzchar(env)) {
    return("auto")
  }
  normalize_chrome_disable_sandbox(env, "CHROMOTE_DISABLE_SANDBOX")
}

normalize_chrome_disable_sandbox <- function(
  value,
  source = "chromote.disable_sandbox"
) {
  if (is.logical(value) && length(value) == 1 && !is.na(value)) {
    return(if (value) "always" else "never")
  }

  if (is.character(value) && length(value) == 1 && !is.na(value)) {
    value <- tolower(trimws(value))
    normalized <- switch(
      value,
      auto = "auto",
      never = ,
      `0` = ,
      no = ,
      false = "never",
      always = ,
      `1` = ,
      yes = ,
      true = "always"
    )
    if (!is.null(normalized)) {
      return(normalized)
    }
  }

  rlang::arg_match(
    value,
    c("auto", "never", "always"),
    error_arg = source
  )
}

# This is a _fast_ function. Do not cache it.
is_inside_ci <- function() {
  !identical(Sys.getenv("CI", unset = ""), "")
}

is_missing_linux_user <- cache_value(function() {
  is_linux() &&
    system("id", ignore.stdout = TRUE) != 0
})

#' Default Chrome arguments
#'
#' A character vector of command-line arguments passed when initializing any new
#' instance of [`Chrome`]. Single on-off arguments are passed as single values
#' (e.g.`"--disable-gpu"`), arguments with a value are given with a nested
#' character vector (e.g. `c("--force-color-profile", "srgb")`). See
#' [here](https://peter.sh/experiments/chromium-command-line-switches/) for a
#' list of possible arguments.
#'
#'
#' @details
#'
#' Default chromote arguments are composed of the following values (when
#' appropriate):
#'
#' * [`"--disable-gpu"`](https://peter.sh/experiments/chromium-command-line-switches/#disable-gpu)
#'   * Only added on Windows, as empirically it appears to be needed
#'     (if not, check runs on GHA never terminate).
#'   * Disables GPU hardware acceleration. If software renderer is not in place, then the GPU process won't launch.
#' * [`"--no-sandbox"`](https://peter.sh/experiments/chromium-command-line-switches/#no-sandbox)
#'   * When `chromote.disable_sandbox` is `"auto"` (the default), added when
#'     the `CI` system environment variable is set, when the user on a Linux
#'     system is not set, when running as root, or when executing inside a
#'     container (Docker, Podman, containerd/Kubernetes, LXC, ...).
#'   * Container detection is a reliability heuristic, not a test of whether
#'     Chrome's sandbox can work. Set `chromote.disable_sandbox = "never"` or
#'     `CHROMOTE_DISABLE_SANDBOX=never` before launching Chrome to skip these
#'     checks and keep the sandbox enabled. Use `"always"` to add the flag
#'     without detection. See [chromote-options].
#'   * Disables the sandbox for all process types that are normally sandboxed,
#'     reducing protection when rendering untrusted content. Meant to be used
#'     as a browser-level switch for testing purposes only.
#'   * Arguments supplied with [set_chrome_args()] or `Chrome$new(args = ...)`
#'     take precedence over this automatic behavior.
#' * [`"--disable-dev-shm-usage"`](https://peter.sh/experiments/chromium-command-line-switches/#disable-dev-shm-usage)
#'   * Added on Linux, or when `CI` system environment variable is set.
#'   * The `/dev/shm` partition is too small in certain VM and container environments, causing Chrome to fail or crash.
#' * [`"--force-color-profile=srgb"`](https://peter.sh/experiments/chromium-command-line-switches/#force-color-profile)
#'   * This means that screenshots taken on a laptop plugged into an external
#'     monitor will often have subtly different colors than one taken when
#'     the laptop is using its built-in monitor. This problem will be even
#'     more likely across machines.
#'   * Force all monitors to be treated as though they have the specified color profile.
#' * [`"--disable-extensions"`](https://peter.sh/experiments/chromium-command-line-switches/#disable-extensions)
#'   * Disable extensions.
#' * [`"--mute-audio"`](https://peter.sh/experiments/chromium-command-line-switches/#mute-audio)
#'   * Mutes audio sent to the audio device so it is not audible during automated testing.
#'
#' @return A character vector of default command-line arguments to be used with
#'   every new [`ChromoteSession`]
#' @describeIn default_chrome_args Returns a character vector of command-line
#'   arguments passed when initializing Chrome. See Details for more
#'   information.
#' @export
default_chrome_args <- function() {
  disable_sandbox <- chrome_disable_sandbox()

  c(
    # Empirically, appears to be needed for check runs to terminate on GHA
    if (is_windows()) "--disable-gpu",

    # > Note: --no-sandbox is not needed if you properly setup a user in the container.
    # https://developers.google.com/web/updates/2017/04/headless-chrome
    if (
      disable_sandbox == "always" ||
        (disable_sandbox == "auto" &&
          (is_inside_ci() ||
            is_missing_linux_user() ||
            is_root_user() ||
            is_inside_container()))
    ) {
      "--no-sandbox"
    },

    # Until we have hundreds of concurrent usage, let's slow things down by
    # using `/tmp` disk folder, rather than shared memory folder `/dev/shm`.
    # This will make things more stable at the cost of accessing disk more often.
    # Great discussion: https://github.com/puppeteer/puppeteer/issues/1834
    # Like Puppeteer and Playwright, always add this on Linux: `/dev/shm` is
    # routinely too small in containers, whatever the runtime.
    if (is_linux() || is_inside_ci()) {
      "--disable-dev-shm-usage" # required bc the target easily crashes
    },

    # Consistent screenshot colors
    # https://github.com/rstudio/chromote/pull/52
    "--force-color-profile=srgb",

    # Have also seen usage of `--ignore-certificate-errors`

    # Generic options to have consistent output
    c(
      '--disable-extensions',
      '--mute-audio'
    )
  )
}

#' @describeIn default_chrome_args Retrieves the default command-line arguments
#'   passed to [`Chrome`] during initialization. Returns either `NULL` or a
#'   character vector.
#' @export
get_chrome_args <- function() {
  if (!exists("chrome_args", envir = globals)) {
    set_chrome_args(default_chrome_args())
  }

  globals$chrome_args
}
reset_chrome_args <- function() {
  rm("chrome_args", envir = globals)
}

#' @describeIn default_chrome_args Sets the default command-line arguments
#'   passed when initializing. Returns the updated defaults.
#' @param args A character vector of command-line arguments (or `NULL`) to be
#'   used with every new [`ChromoteSession`].
#' @export
#' @examples
#' old_chrome_args <- get_chrome_args()
#'
#' # Disable the gpu and use of `/dev/shm`
#' set_chrome_args(c("--disable-gpu", "--disable-dev-shm-usage"))
#'
#' #... Make new `Chrome` or `ChromoteSession` instance
#'
#' # Restore old defaults
#' set_chrome_args(old_chrome_args)
set_chrome_args <- function(args) {
  set_args <- function(args_) {
    # Using $ to set `NULL` is safe within environments
    globals$chrome_args <- args_
    invisible(args_)
  }

  # Validate
  default_args <- unique(unlist(args))
  if (length(default_args) == 0) {
    return(set_args(NULL))
  }
  if (
    anyNA(default_args) || !any(vapply(default_args, is.character, logical(1)))
  ) {
    stop("`set_chrome_args()` only accepts a character vector or `NULL`")
  }

  # Set
  return(set_args(default_args))
}
