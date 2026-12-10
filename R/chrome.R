#' Local Chrome process
#'
#' @description
#' This is a subclass of [`Browser`] that represents a local browser. It extends
#' the [`Browser`] class with a [`processx::process`] object, which represents
#' the browser's system process.
#' @export
Chrome <- R6Class(
  "Chrome",
  inherit = Browser,
  public = list(
    #' @description Create a new Chrome object.
    #' @param path Location of chrome installation
    #' @param args A character vector of command-line arguments passed when
    #'   initializing Chrome. Single on-off arguments are passed as single
    #'   values (e.g.`"--disable-gpu"`), arguments with a value are given with a
    #'   nested character vector (e.g. `c("--force-color-profile", "srgb")`).
    #'   See
    #'   [here](https://peter.sh/experiments/chromium-command-line-switches/)
    #'   for a list of possible arguments. Defaults to [`get_chrome_args()`].
    #'   Unless `--user-data-dir` is supplied, Chrome uses a unique profile
    #'   directory under `tempdir()`, which R removes on normal R session exit.
    #' @return A new `Chrome` object.
    #' @seealso [`get_chrome_args()`]
    initialize = function(path = find_chrome(), args = get_chrome_args()) {
      if (is.null(path)) {
        stop("Invalid path to Chrome")
      }
      private$adopt(path, launch_chrome(path, args))
    },
    #' @description Browser application path
    get_path = function() private$path
  ),
  private = list(
    path = NULL,
    # Takes ownership of an already launched browser, so that every way of
    # constructing a local `Chrome` sets exactly the same fields.
    adopt = function(path, res) {
      private$host <- "127.0.0.1"
      private$process <- res$process
      private$port <- res$port
      private$path <- path
    }
  )
)

# A `Chrome` whose process was already launched by `launch_chrome_impl()`.
# `Chromote$new()` runs the launch itself so that the launch and the initial
# connection are one guarded attempt per port. With a `NULL` classname the
# class vector is the same as a plain `Chrome`'s, so the subclass is
# indistinguishable from the exported class.
ChromeLaunched <- R6Class(
  NULL,
  inherit = Chrome,
  public = list(
    initialize = function(path, res) private$adopt(path, res)
  )
)

#' Remote Chrome process
#'
#' @description
#' Remote Chrome process
#'
#' @export
ChromeRemote <- R6Class(
  "ChromeRemote",
  inherit = Browser,
  public = list(
    #' @description Create a new ChromeRemote object.
    #' @param host A string that is a valid IPv4 or IPv6 address. `"0.0.0.0"`
    #' represents all IPv4 addresses and `"::/0"` represents all IPv6 addresses.
    #' @param port A number or integer that indicates the server port.
    initialize = function(host, port) {
      private$host <- host
      private$port <- port
    },

    #' @description Is the remote service alive?
    is_alive = function() {
      url <- sprintf("http://%s:%s/json/version", private$host, private$port)

      tryCatch(
        {
          # If we can read info from the remote host, then it's alive
          suppressWarnings(fromJSON(url))
          TRUE
        },
        error = function(err) FALSE
      )
    },

    #' @description chromote does not manage remote processes, so closing a
    #'   remote Chrome browser does nothing. You can send a `Browser$close()`
    #'   command if this is really something you want to do.
    close = function() {
      # chromote didn't start this process, so we won't kill it or close it.
      invisible(TRUE)
    }
  )
)

#' Find path to Chrome or Chromium browser
#'
#' @description
#' \pkg{chromote} requires a Chrome- or Chromium-based browser with support for
#' the Chrome DevTools Protocol. There are many such browser variants,
#' including [Google Chrome](https://www.google.com/chrome/),
#' [Chromium](https://www.chromium.org/chromium-projects/),
#' [Microsoft Edge](https://explore.microsoft.com/en-us/edge/) and others.
#'
#' If you want \pkg{chromote} to use a specific browser, set the
#' `CHROMOTE_CHROME` environment variable to the full path to the browser's
#' executable. Note that when `CHROMOTE_CHROME` is set, \pkg{chromote} will use
#' the value without any additional checks. On Mac, for example, one could use
#' Microsoft Edge by setting `CHROMOTE_CHROME` with the following:
#'
#' ```r
#' Sys.setenv(
#'   CHROMOTE_CHROME = "/Applications/Microsoft Edge.app/Contents/MacOS/Microsoft Edge"
#' )
#' ```
#'
#' When `CHROMOTE_CHROME` is not set, `find_chrome()` will perform a limited
#' search to find a reasonable executable. On Windows, `find_chrome()` consults
#' the registry to find `chrome.exe`. On Mac, it looks for `Google Chrome` in
#' the `/Applications` folder (or tries the same checks as on Linux). On Linux,
#' it searches for several common executable names.
#'
#' @examples
#' find_chrome()
#'
#' @returns A character vector with the value of `CHROMOTE_CHROME`, or a path to
#'   the discovered Chrome executable. If no path to is found, `find_chrome()`
#'   returns `NULL`.
#'
#' @export
find_chrome <- function() {
  if (Sys.getenv("CHROMOTE_CHROME") != "") {
    return(Sys.getenv("CHROMOTE_CHROME"))
  }

  path <-
    if (is_mac()) {
      inform_if_chrome_not_found(find_chrome_mac())
    } else if (is_windows()) {
      inform_if_chrome_not_found(find_chrome_windows())
    } else if (is_linux() || is_openbsd()) {
      inform_if_chrome_not_found(
        find_chrome_linux(),
        searched_for = "`google-chrome`, `chromium-browser` and `chrome` were",
        extra_advice = "or adding one of these executables to your PATH"
      )
    } else {
      message("Platform currently not supported")
      NULL
    }

  path
}

chrome_verify <- function(path = find_chrome()) {
  if (is_windows() && basename(path) != "chrome-headless-shell.exe") {
    return(chrome_verify_windows())
  }

  processx::run(
    command = path,
    args = c("--headless", "--version"),
    timeout = 2,
    error_on_status = FALSE
  )
}

chrome_verify_windows <- function(path = find_chrome()) {
  # Returns something similar to chrome_verify() for Windows, without actually
  # launching chrome, since `--version` doesn't work there.

  status <- function(code = 0, stdout = "", stderr = "") {
    list(status = code, stdout = stdout, stderr = stderr, timeout = FALSE)
  }

  path <- normalizePath(path)
  if (!file.exists(path)) {
    return(status(-1, stderr = sprintf("%s does not exist", path)))
  }

  has_powershell <- nzchar(Sys.which("powershell"))
  has_wmic <- nzchar(Sys.which("wmic"))
  status_unknown_version <- status(
    stdout = "Unknown (please manually verify the Chrome version)"
  )

  if (!has_powershell && !has_wmic) {
    return(status_unknown_version)
  }

  version <- ""

  if (has_powershell) {
    version <- chrome_windows_version_powershell(path)
  }

  if (!nzchar(version) && has_wmic) {
    version <- chrome_windows_version_wmic(path)
  }

  if (identical(version, "")) {
    return(status_unknown_version)
  }

  status(stdout = version)
}

chrome_windows_version_powershell <- function(path) {
  # Uses PowerShell to get the Chrome version
  command <- sprintf("(Get-Item \"%s\").VersionInfo.FileVersion", path)
  output <- system2(
    "powershell",
    c("-Command", shQuote(command)),
    stdout = TRUE
  )

  if (identical(output, "")) {
    return("")
  }

  output <- trimws(output)
  output <- output[nzchar(output)]
  if (length(output) > 0) output[[1]] else ""
}

chrome_windows_version_wmic <- function(path) {
  # Uses WMIC to get the Chrome version
  wmic_cmd <- sprintf(
    'wmic datafile where "name=\'%s\'" get version /value',
    gsub("\\\\", "\\\\\\\\", path)
  )

  output <- tryCatch(
    system(wmic_cmd, intern = TRUE),
    error = function(err) ""
  )

  if (identical(output, "")) {
    return("")
  }

  # Returns possibly several lines, one of which looks like
  # "Version=128.0.6613.85\r"
  output <- trimws(output)
  version <- grep("^Version=", output, value = TRUE)
  version <- sub("Version=", "", version)
  version <- paste(version, collapse = ", ") # might have more than one line

  return(version)
}

#' Show information about the chromote package and Chrome browser
#'
#' This function gathers information about the operating system, R version,
#' chromote package version, environment variables, Chrome path, and Chrome
#' arguments. It also verifies the Chrome installation and retrieves its version.
#'
#' @return A list containing the following elements:
#' \describe{
#'   \item{os}{The operating system platform.}
#'   \item{version_r}{The version of R.}
#'   \item{version_chromote}{The version of the chromote package.}
#'   \item{envvar}{The value of the `CHROMOTE_CHROME` environment variable.}
#'   \item{path}{The path to the Chrome browser.}
#'   \item{args}{A vector of Chrome arguments.}
#'   \item{version}{The version of Chrome (if verification is successful).}
#'   \item{error}{The error message (if verification fails).}
#'   \item{.check}{A list with the status and output of the Chrome verification.}
#' }
#'
#' @examples
#' chromote_info()
#'
#' @export
chromote_info <- function() {
  pkg_version <- as.character(utils::packageVersion("chromote"))
  pkg_ref <- utils::packageDescription("chromote")$RemotePkgRef

  if (!is.null(pkg_ref) && !identical("chromote", pkg_ref)) {
    pkg_version <- sprintf("%s (%s)", pkg_version, pkg_ref)
  }

  info <- structure(
    list(
      os = as.character(R.version["platform"]),
      version_r = R.version.string,
      version_chromote = pkg_version,
      envvar = Sys.getenv("CHROMOTE_CHROME", ""),
      path = find_chrome(),
      args = c(chrome_headless_mode(), get_chrome_args())
    ),
    class = c("chromote_info", "list")
  )

  if (is.null(info$path)) {
    return(info)
  }

  info$.check <- chrome_verify(info$path)

  if (info$.check$status == 0) {
    info$version <- trimws(info$.check$stdout)
  } else {
    info$error <- info$.check$stderr
  }

  info
}

#' @export
print.chromote_info <- function(x, ...) {
  cat0 <- function(...) cat(..., "\n", sep = "")
  wrap <- function(x, nchar = 9) {
    x <- strwrap(x, width = getOption("width") - nchar, exdent = nchar)
    paste(x, collapse = "\n")
  }

  cat0("---- {chromote} ----")

  cat0("   System: ", x$os)
  cat0("R version: ", x$version_r)
  cat0(" chromote: ", x$version_chromote)

  cat0("\n---- Chrome ----")

  if (is.null(x$path)) {
    cat0(
      "Path: !! ",
      wrap("Could not find Chrome, is it installed on this system?")
    )
    cat0("      !! ", wrap("If yes, see `?find_chrome()` for help."))
    return(invisible(x))
  }

  cat0(
    "   Path: ",
    x$path,
    if (identical(x$path, x$envvar)) " (set by CHROMOTE_CHROME envvar)"
  )
  cat0("Version: ", x$version %||% "(unknown)")
  cat0("   Args: ", wrap(paste(x$args, collapse = " ")))
  if (x$.check$timeout) {
    cat0("  Error: Timed out.")
    cat0("  Error message:")
    cat0(x$error)
  } else if (!is.null(x$error)) {
    cat0("  Error: ", x$error)
  }
  invisible(x)
}

find_chrome_windows <- function() {
  tryCatch(
    {
      path <- utils::readRegistry(
        "SOFTWARE\\Microsoft\\Windows\\CurrentVersion\\App Paths\\chrome.exe\\"
      )
      path[["(Default)"]]
    },
    error = function(e) {
      NULL
    }
  )
}

find_chrome_mac <- function() {
  path_default <- "/Applications/Google\ Chrome.app/Contents/MacOS/Google\ Chrome"
  if (file.exists(path_default)) {
    return(path_default)
  }

  find_chrome_linux()
}

find_chrome_linux <- function() {
  possible_names <- c(
    "google-chrome",
    "google-chrome-stable",
    "chromium-browser",
    "chromium",
    "google-chrome-beta",
    "google-chrome-unstable",
    "chrome"
  )

  for (path in possible_names) {
    path <- Sys.which(path)
    if (nzchar(path)) {
      # `Sys.which()` names the result after the binary
      return(unname(path))
    }
  }

  NULL
}

inform_if_chrome_not_found <- function(
  path,
  searched_for = "Google Chrome was",
  extra_advice = ""
) {
  if (!is.null(path)) {
    return(invisible(path))
  }

  message(
    searched_for,
    " not found. ",
    "Try setting the `CHROMOTE_CHROME` environment variable to the executable ",
    "of a Chromium-based browser, such as Google Chrome, Chromium or Brave",
    if (nzchar(extra_advice)) " ",
    extra_advice,
    "."
  )

  NULL
}

chrome_headless_mode <- function() {
  opt <- getOption("chromote.headless", NULL)
  env <- Sys.getenv("CHROMOTE_HEADLESS", "")
  env <- if (nzchar(env)) env else NULL

  # TODO Chrome v128 changed the default from --headless=old to --headless=new
  # in 2024-08. Old headless mode was effectively a separate browser render,
  # and while more performant did not share the same browser implementation as
  # headful Chrome. New headless mode will likely be useful to some, but in most
  # chromote use cases -- printing to PDF and testing -- we are not ready to
  # move to the new mode. Even once removed, the option may be useful if we
  # add support downloading specific versions of Chrome. (See rstudio/chromote#171)
  # 2025-01-16: Chrome v132 removed headless mode (rstudio/chromote#187)
  mode <- opt %||% env

  if (is.null(mode)) {
    return("--headless")
  }

  # Just pass headless along directly, Chrome will error if needed
  sprintf("--headless=%s", mode)
}

# A DevTools response is required so that an unrelated service holding the
# port doesn't count.
chrome_debug_port_open <- function(port) {
  handle <- curl::new_handle(timeout_ms = 1000, connecttimeout_ms = 1000)
  tryCatch(
    {
      response <- curl::curl_fetch_memory(
        sprintf("http://127.0.0.1:%d/json/version", port),
        handle = handle
      )
      identical(response$status_code, 200L) &&
        grepl('"Browser"', rawToChar(response$content), fixed = TRUE)
    },
    error = function(e) FALSE
  )
}

# The relaunched child needs a moment to start serving the port.
chrome_wait_for_debug_port <- function(port, timeout = 3) {
  end <- Sys.time() + timeout
  repeat {
    if (chrome_debug_port_open(port)) {
      return(TRUE)
    }
    if (Sys.time() >= end) {
      return(FALSE)
    }
    Sys.sleep(0.1)
  }
}

# Browser-specific advice for launch failures, keyed by executable name.
browser_launch_advice <- function(path) {
  if (is.null(path)) {
    return(NULL)
  }

  name <- tolower(basename(path))
  name <- sub("\\.exe$", "", name)
  name <- switch(name, "microsoft edge" = "msedge", name)

  switch(
    name,
    msedge = c(
      "Microsoft Edge can relaunch itself on startup. Try adding {.code --edge-skip-compat-layer-relaunch} to the browser arguments with {.fn chromote::set_chrome_args}."
    )
  )
}

# Chrome reports these errors when it cannot create its sandbox, e.g. when
# running as root in a container without --no-sandbox, or when the kernel or
# seccomp profile blocks the user namespace sandbox. Whatever container
# detection missed, the browser's own error message is the ground truth.
chrome_sandbox_error_patterns <- c(
  "No usable sandbox!",
  "Running as root without --no-sandbox",
  "Failed to move to new namespace",
  "crbug.com/312537",
  "crbug.com/638180"
)

chrome_sandbox_advice <- function(error_logs = "") {
  matches <- vapply(
    chrome_sandbox_error_patterns,
    grepl,
    logical(1),
    x = error_logs,
    fixed = TRUE
  )
  if (!any(matches)) {
    return(NULL)
  }

  paste0(
    "Chrome could not start its sandbox. Try adding --no-sandbox to the browser arguments with set_chrome_args(), or run Chrome as a non-root user in an environment that allows user namespaces."
  )
}

launch_chrome <- function(path = find_chrome(), args = get_chrome_args()) {
  if (is.null(path)) {
    stop("Invalid path to Chrome")
  }

  # Used by `Chrome$new()`. Each candidate port is one attempt, so a process
  # that never serves a usable endpoint is cleaned up before the next port.
  # `Chromote$new()` runs its own loop, covering the connection as well.
  with_random_port(
    function(port) {
      attempt <- chrome_attempt_new()
      with_chrome_attempt(attempt, {
        res <- launch_chrome_impl(path, args, port, attempt)
        chrome_attempt_disarm(attempt)
        res
      })
    }
  )
}

# =============================================================================
# Local launch attempts
# =============================================================================
#
# One attempt covers everything chromote does for a single candidate port:
# spawning the process, discovering its DevTools endpoint and, for `Chromote`,
# the WebSocket handshake and verification. The attempt records what it created
# and a guard (`with_chrome_attempt()`) cleans up exactly that if the attempt
# fails, is interrupted, or exits any other way before `chrome_attempt_disarm()`.
#
# Cleanup uses only the registered process handle and WebSocket. It never sends
# `Browser.close` or another CDP command, because the endpoint is not yet known
# to belong to the process chromote started.
chrome_attempt_new <- function() {
  attempt <- new.env(parent = emptyenv())
  attempt$armed <- TRUE
  attempt$process <- NULL
  attempt$ws <- NULL
  attempt$loop <- NULL
  attempt
}

chrome_attempt_register_process <- function(attempt, process) {
  attempt$process <- process
  invisible(attempt)
}

chrome_attempt_register_ws <- function(attempt, ws) {
  attempt$ws <- ws
  invisible(attempt)
}

chrome_attempt_register_loop <- function(attempt, loop) {
  attempt$loop <- loop
  invisible(attempt)
}

# Keep the process and connection alive; they now belong to the caller.
chrome_attempt_disarm <- function(attempt) {
  attempt$armed <- FALSE
  attempt$process <- NULL
  attempt$ws <- NULL
  attempt$loop <- NULL
  invisible(attempt)
}

with_chrome_attempt <- function(attempt, code) {
  on.exit(chrome_attempt_cleanup(attempt), add = TRUE)
  code
}

# Time to wait after SIGTERM before killing, and after the kill before giving up
# on reaping, in milliseconds.
chrome_attempt_term_grace <- 2000
chrome_attempt_reap_wait <- 1000

# Idempotent; does nothing once disarmed. Each step is isolated so that a
# failure in one never skips the others or masks the error that ended the
# attempt.
chrome_attempt_cleanup <- function(attempt) {
  if (!isTRUE(attempt$armed)) {
    return(invisible())
  }
  attempt$armed <- FALSE

  ws <- attempt$ws
  process <- attempt$process
  loop <- attempt$loop
  attempt$ws <- NULL
  attempt$process <- NULL
  attempt$loop <- NULL

  if (!is.null(ws)) {
    try(
      if (ws$readyState() %in% c(0L, 1L)) {
        ws$close()
      },
      silent = TRUE
    )
  }

  if (!is.null(process)) {
    # A wrapper launcher can exit on SIGTERM while a descendant ignores it, and
    # once the wrapper is gone its descendants can no longer be found. Record
    # them while the wrapper is alive so survivors can be killed afterward.
    descendants <- chrome_attempt_descendants(process)

    try(
      if (process$is_alive()) {
        process$signal(tools::SIGTERM)
        process$wait(chrome_attempt_term_grace)
      },
      silent = TRUE
    )
    try(
      if (process$is_alive()) {
        process$kill()
      },
      silent = TRUE
    )
    # Reap through the handle, including a process that had already exited.
    try(process$wait(chrome_attempt_reap_wait), silent = TRUE)
    chrome_attempt_kill_survivors(descendants)
  }

  if (!is.null(loop)) {
    try(later::destroy_loop(loop), silent = TRUE)
  }

  invisible()
}

# `ps` handles for every descendant of a spawned process that is still alive.
# Handles carry the process creation time, so a recycled pid is never mistaken
# for the original descendant. Best effort: returns an empty list when `ps` is
# unavailable or the process cannot be inspected.
chrome_attempt_descendants <- function(process) {
  if (!ps_available()) {
    return(list())
  }
  tryCatch(
    {
      if (!process$is_alive()) {
        return(list())
      }
      ps::ps_children(ps::ps_handle(pid = process$get_pid()), recursive = TRUE)
    },
    error = function(cnd) list()
  )
}

chrome_attempt_kill_survivors <- function(descendants) {
  for (handle in descendants) {
    try(
      if (ps::ps_is_running(handle)) {
        ps::ps_kill(handle)
      },
      silent = TRUE
    )
  }
  invisible()
}

# Whether the DevTools protocol endpoint answers. The request is bounded by
# `timeout` seconds (the remaining polling budget), so a listener that accepts
# the connection but never responds cannot outlast the caller's deadline.
# Any failure, including a timeout, is signaled as an error so that the caller
# keeps polling until its own deadline.
chrome_protocol_endpoint_ready <- function(port, timeout = 1) {
  timeout_ms <- max(1L, as.integer(ceiling(timeout * 1000)))
  handle <- curl::new_handle(
    timeout_ms = timeout_ms,
    connecttimeout_ms = timeout_ms
  )
  response <- curl::curl_fetch_memory(
    sprintf("http://127.0.0.1:%d/json/protocol", port),
    handle = handle
  )
  if (!identical(response$status_code, 200L)) {
    stop("the DevTools protocol endpoint did not return HTTP 200")
  }
  TRUE
}

launch_chrome_impl <- function(path, args, port, attempt) {
  # Create temp locations for logs, crashes, and profiles, grouped by launch
  tmp_session <- tempfile("chrome-", fileext = "%s")
  path_dir_crash <- sprintf(tmp_session, "-crashpad")
  path_stdout <- sprintf(tmp_session, "-stdout.log")
  path_stderr <- sprintf(tmp_session, "-stderr.log")

  # Chrome's implicit profile survives forced shutdowns; R cleans up tempdir().
  if (!any(grepl("^--user-data-dir($|=)", args))) {
    args <- c(
      paste0("--user-data-dir=", sprintf(tmp_session, "-profile")),
      args
    )
  }

  # Skip candidates that already have a listener before spawning Chrome.
  if (port_has_listener(port)) {
    rlang::abort(
      sprintf(
        "Port 127.0.0.1:%d already has a listener, so it cannot be used for Chrome's debugging port.",
        port
      ),
      class = chromote_error_class("port_occupied")
    )
  }

  # A spawn failure does not depend on the port, so stop the port search here.
  p <- tryCatch(
    process$new(
      command = path,
      args = c(
        chrome_headless_mode(),
        paste0("--remote-debugging-port=", port),
        paste0("--remote-allow-origins=http://127.0.0.1:", port),
        paste0("--crash-dumps-dir=", path_dir_crash),
        args
      ),
      supervise = TRUE,
      stdout = path_stdout,
      stderr = path_stderr,
      echo_cmd = getOption("chromote.launch.echo_cmd", FALSE)
    ),
    error = function(cnd) {
      cli::cli_abort(
        "Failed to start Chrome. The operating system could not launch the executable at {.path {path}}. Check that the path exists and is executable, or run {.code chromote_info()} to check your settings.",
        class = chromote_error_class("stop_port_search", legacy = TRUE),
        # processx wraps the informative OS error in an uninformative "Native
        # call to processx_exec failed" layer; keep only the leaf.
        parent = cnd$parent %||% cnd
      )
    }
  )
  chrome_attempt_register_process(attempt, p)

  connected <- FALSE
  timeout <- chromote_timeout("connect")
  end <- Sys.time() + timeout
  while (!connected && Sys.time() < end) {
    if (!p$is_alive()) {
      error_logs_path <- p$get_error_file()
      error_logs <- paste(readLines(error_logs_path), collapse = "\n")
      stdout_file <- p$get_output_file()

      # If the debugging port is open, the browser relaunched itself and a
      # child process holds the port; retrying would orphan more browsers
      # (#243).
      if (chrome_wait_for_debug_port(port)) {
        rlang::abort(
          c(
            sprintf(
              "The browser process exited before chromote could connect to it, but the debugging port at 127.0.0.1:%d is open. The browser probably relaunched itself and the port is now served by a child process that chromote did not launch and cannot supervise.",
              port
            ),
            browser_launch_advice(path),
            sprintf("Browser log file: %s", error_logs_path)
          ),
          class = chromote_error_class(
            "browser_relaunch",
            "stop_port_search",
            legacy = TRUE
          )
        )
      }

      # Every other early exit recurs on every candidate port, so stop the
      # port search with the browser's own diagnostics. A message that merely
      # looks like a port conflict (e.g. a bind failure in the browser's
      # logs) does not change this: the process is gone and no browser
      # serves the port.
      verify <- chrome_verify()

      msg <- "Failed to start Chrome. "
      msg <- c(
        msg,
        if (verify$status == 0) {
          "Chrome is available on your system, so this error may be a configuration issue. "
        } else {
          "Chrome does not appear to be runnable on your system. "
        },
        "Try `chromote_info()` to check and verify your settings. "
      )
      sandbox_advice <- chrome_sandbox_advice(error_logs)
      if (!is.null(sandbox_advice)) {
        msg <- c(msg, "\n\n", sandbox_advice)
      }
      if (nzchar(error_logs)) {
        msg <- c(
          msg,
          sprintf(
            "\nLog file: %s\nError:\n%s",
            error_logs_path,
            trimws(error_logs)
          )
        )
      } else {
        msg <- c(msg, "No error messages were logged.")
      }
      if (file.info(stdout_file)$size > 0) {
        msg <- c(
          msg,
          "\nThe following log file may contain more information:\n",
          stdout_file
        )
      }

      rlang::abort(
        paste0(msg, collapse = ""),
        class = chromote_error_class("stop_port_search", legacy = TRUE)
      )
    }

    tryCatch(
      {
        # Find port number from output
        output <- readLines(p$get_error_file())
        output <- output[grepl("^DevTools listening on ws://", output)]
        if (length(output) != 1) {
          stop()
        } # Just break out of the tryCatch

        output_port <- sub(
          "^DevTools listening on ws://[0-9\\.]+:(\\d+)/.*",
          "\\1",
          output
        )
        output_port <- as.integer(output_port)
        if (is.na(output_port) || output_port != port) {
          stop()
        }

        if (
          !chrome_protocol_endpoint_ready(
            port,
            as.numeric(end - Sys.time(), units = "secs")
          )
        ) {
          break
        } # Failed to connect

        connected <- TRUE
      },
      warning = function(e) {},
      error = function(e) {}
    )

    Sys.sleep(0.1)
  }

  if (!connected) {
    # The process is alive but never served a usable endpoint. The attempt
    # guard cleans it up and a fresh candidate port is tried. The browser's
    # logs stay attached to the error so that an exhausted port search can
    # still show them.
    error_logs_path <- p$get_error_file()
    stdout_file <- p$get_output_file()
    rlang::abort(
      c(
        paste("Chrome debugging port not open after", timeout, "seconds."),
        sprintf("Browser log file: %s", error_logs_path),
        if (file.info(stdout_file)$size > 0) {
          sprintf(
            "The following log file may contain more information: %s",
            stdout_file
          )
        }
      ),
      class = chromote_error_class("launch_timeout")
    )
  }

  list(
    process = p,
    port = port
  )
}
