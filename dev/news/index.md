# Changelog

## chromote (development version)

### New features

- New scoped timeout options `chromote.timeout.command` and
  `chromote.timeout.connect` override the general `chromote.timeout`
  option, which is now the fallback for both. `chromote.timeout.command`
  sets the initial `default_timeout` of a new `Chromote` object
  (previously hard-coded to 10 seconds), and `chromote.timeout.connect`
  applies to launching and connecting to Chrome.
  ([\#249](https://github.com/rstudio/chromote/issues/249))

- New `chromote.disable_sandbox` option and `CHROMOTE_DISABLE_SANDBOX`
  environment variable control whether chromote adds `--no-sandbox` to
  the default Chrome arguments. Use `"never"` to skip automatic
  detection and keep Chrome’s sandbox enabled, or `"always"` to disable
  the sandbox without detection. The default, `"auto"`, preserves the
  detection-based behavior. Boolean aliases are also accepted.
  ([\#250](https://github.com/rstudio/chromote/issues/250))

- CDP protocol errors from `send_command()` and the `ChromoteSession`
  command methods are now conditions of class `chromote_error_command`,
  with the message formatted as `message [code]`. The `code` and `data`
  returned by the browser are available as fields on the condition, and
  a string `data` is also shown in the error message.
  ([\#247](https://github.com/rstudio/chromote/issues/247))

- Timeouts waiting for a command response, an event, or the browser
  connection now signal conditions of class
  `chromote_error_command_timeout`, `chromote_error_event_timeout` and
  `chromote_error_connect_timeout`, which all inherit from
  `chromote_error_timeout`.
  ([\#247](https://github.com/rstudio/chromote/issues/247)) On the
  default local launch path, a WebSocket connection timeout is retried
  on fresh candidate ports and, if every attempt fails, surfaces as an
  error of class `chromote_error_no_available_port` whose message and
  parent carry the final attempt’s error.

- All errors signaled by chromote now inherit from `chromote_error`, and
  each has a `chromote_error_<name>` class. The previous classes
  (`error_no_available_port`, `error_stop_port_search`,
  `error_browser_relaunch` and `error_chrome_invalid_binary`) are still
  included for backward compatibility.
  ([\#247](https://github.com/rstudio/chromote/issues/247))

- [`chrome_versions_add()`](https://rstudio.github.io/chromote/dev/reference/chrome_versions.md)
  and related functions now support `linux-arm64` (AArch64) systems,
  following the release of Chrome for Testing builds for Linux ARM64.
  (thanks [@king-of-poppk](https://github.com/king-of-poppk),
  [\#248](https://github.com/rstudio/chromote/issues/248))

- New `rstudio/chromote/setup-chromote` GitHub Action installs chromote,
  downloads and caches a specific version of Chrome (or `latest-stable`)
  and sets `CHROMOTE_CHROME`. See
  [`vignette("github-actions")`](https://rstudio.github.io/chromote/dev/articles/github-actions.md).

### Bug fixes

- When launching Chrome, chromote now skips a candidate debugging port
  that already has a listener on 127.0.0.1 and tries another one,
  without starting Chrome, up to the existing limit of ten candidate
  ports. ([\#231](https://github.com/rstudio/chromote/issues/231),
  [\#256](https://github.com/rstudio/chromote/issues/256))

- A failed launch attempt no longer leaves a Chrome process behind. If a
  browser stays alive but never serves a usable IPv4 DevTools endpoint,
  chromote now terminates it before trying the next port. The same
  applies when you supply a local `browser=` and initialization fails;
  remote browsers are never terminated locally.
  ([\#231](https://github.com/rstudio/chromote/issues/231),
  [\#256](https://github.com/rstudio/chromote/issues/256))

- `Chromote$new(multi_session = FALSE)` no longer fails with “Expected
  string vector of length 1” on current versions of Chrome, whose
  `/json` target list includes non-page targets. chromote now connects
  to the first page target.
  ([\#258](https://github.com/rstudio/chromote/issues/258))

- A failed launch attempt now also stops browser processes started by a
  wrapper launcher that exit on SIGTERM while their child ignores it.
  ([\#231](https://github.com/rstudio/chromote/issues/231),
  [\#256](https://github.com/rstudio/chromote/issues/256))

- When every candidate port fails, the error is still of class
  `chromote_error_no_available_port`, but it now shows the final
  attempt’s detailed launch error, including the browser log paths,
  instead of a generic “Cannot find an available port” message. The same
  error is available as the condition’s parent.
  ([\#231](https://github.com/rstudio/chromote/issues/231),
  [\#256](https://github.com/rstudio/chromote/issues/256))

- Chrome’s own log wording, such as a bind failure, is no longer used to
  decide which launch errors are retried.
  ([\#231](https://github.com/rstudio/chromote/issues/231),
  [\#256](https://github.com/rstudio/chromote/issues/256))

- When connecting to a locally launched browser, chromote now verifies
  that the DevTools endpoint belongs to the Chrome process it just
  launched, or to a descendant of that process (as when a wrapper
  launcher such as `xvfb-run` starts the browser), before sending any
  other command to it. If the endpoint belongs to some other browser, or
  ownership cannot be established, chromote closes only its own
  connection, cleans up the process it launched, and retries on a fresh
  candidate port; it never sends `Browser.close` or any other command to
  the unrelated endpoint. Detecting a descendant process uses the
  suggested ps package; without it, only the launched process itself is
  accepted. ([\#256](https://github.com/rstudio/chromote/issues/256))

- Chrome now uses a unique profile directory under R’s
  [`tempdir()`](https://rdrr.io/r/base/tempfile.html) unless
  `--user-data-dir` is supplied. This ensures that R removes these
  profiles on normal session exit, even if Chrome was forcibly stopped,
  instead of leaving them in Chrome’s headless profile directory.
  ([\#239](https://github.com/rstudio/chromote/issues/239))

- Launching a browser that relaunched itself, e.g. Microsoft Edge on
  Windows, now stops immediately with a clear error suggesting
  `--edge-skip-compat-layer-relaunch` for Edge, instead of retrying
  every port and reporting “Cannot find an available port”
  ([\#243](https://github.com/rstudio/chromote/issues/243)).

- Cached Chrome binaries are now validated before use. A cache entry
  that is empty, missing its executable, not executable on Unix, or
  blocked by a file where a directory is expected now fails with an
  error of class `error_chrome_invalid_binary`. The error gives the
  exact commands to remove and reinstall the binary. Invalid cache
  entries are not modified or automatically re-downloaded.
  ([\#242](https://github.com/rstudio/chromote/issues/242))

- Freshly downloaded Chrome binaries are extracted to a staging
  directory and validated before anything is installed. Only the
  binary’s platform directory is published into the cache, so sibling
  binaries are left untouched. Temporary archives and staging
  directories are removed on every exit path.
  ([\#242](https://github.com/rstudio/chromote/issues/242))

- Chrome process-creation failures now stop immediately and preserve the
  original error, instead of being reported as unavailable ports.
  Existing generic startup retries are unchanged.
  ([\#242](https://github.com/rstudio/chromote/issues/242))

- Chrome is now launched with `--no-sandbox` when running as root or
  inside any OCI-style container (Docker, Podman, containerd/Kubernetes,
  LXC, …), not only Docker. Container detection no longer relies on
  Docker-specific markers or cgroup v1 membership, which is invisible on
  modern cgroup v2 hosts, e.g. Posit Connect Cloud. When Chrome fails to
  launch because it could not start its sandbox, the error now suggests
  adding `--no-sandbox`.
  ([\#250](https://github.com/rstudio/chromote/issues/250))

- On Linux, `--disable-dev-shm-usage` is now always added, matching
  Puppeteer and Playwright, instead of only on CI or inside Docker.
  `/dev/shm` is routinely too small in containers of any runtime, and
  the cost is only some extra I/O in `/tmp`.
  ([\#250](https://github.com/rstudio/chromote/issues/250))

## chromote 0.5.1

CRAN release: 2025-04-24

### New features

- `ChromoteSession` gets a new helper method, `$go_to()`. This is an
  easier way of reliably waiting for a page load, instead of using
  `Page$loadEventFired()` and `Page$navigate()` together.
  ([\#221](https://github.com/rstudio/chromote/issues/221))

- `ChromoteSession$view()` now accommodates the new DevTools Frontend
  URL used by Chrome v135 and later
  ([\#225](https://github.com/rstudio/chromote/issues/225),
  [\#226](https://github.com/rstudio/chromote/issues/226)).

## chromote 0.5.0

CRAN release: 2025-03-21

### New features

- chromote now includes experimental features to download versioned
  binaries of Chrome and `chrome-headless-shell` for Mac (x64 or arm64),
  Windows (32- or 64-bit) or Linux (x86-64) from the [Chrome for
  Testing](https://googlechromelabs.github.io/chrome-for-testing/)
  service. ([\#198](https://github.com/rstudio/chromote/issues/198))
  - Use
    [`with_chrome_version()`](https://rstudio.github.io/chromote/dev/reference/with_chrome_version.md)
    or
    [`local_chrome_version()`](https://rstudio.github.io/chromote/dev/reference/with_chrome_version.md)
    to temporarily switch to a specific version of Chrome. The
    appropriate binary will be downloaded automatically if not yet
    available locally.
  - Use
    [`chrome_versions_list()`](https://rstudio.github.io/chromote/dev/reference/chrome_versions_list.md)
    to list installed or available versions of Chrome.
  - Or use
    [`chrome_versions_add()`](https://rstudio.github.io/chromote/dev/reference/chrome_versions.md)
    and
    [`chrome_versions_remove()`](https://rstudio.github.io/chromote/dev/reference/chrome_versions.md)
    to manually add or remove a specific version of Chrome from
    chromote’s cache.
- `ChromoteSession` gains two new helper methods: `$set_viewport_size()`
  and `$get_viewport_size()`. These methods allow you to change the
  viewport size – effectively the virtual window size for a page – or to
  get the current viewport size. If you previously relied on
  `$Emulation$setVisibleSize()` (now a deprecated method in the Chrome
  DevTools Protocol), `$set_viewport_size()` is a good replacement as it
  uses
  [Emulation.setDeviceMetricsOverride](https://chromedevtools.github.io/devtools-protocol/tot/Emulation/#method-setDeviceMetricsOverride)
  instead. ([\#206](https://github.com/rstudio/chromote/issues/206))

### Improvements

- `ChromoteSession$new()` gains a `mobile` argument that can be used to
  set the device emulation in that session to emulate a mobile browser.
  The default is `mobile = FALSE`, which matches previous behavior.
  ([\#205](https://github.com/rstudio/chromote/issues/205))

- `Chromote` and `ChromoteSesssion` gain an `$auto_events_enable_args()`
  method that sets that arguments used by chromote’s auto-events feature
  when calling the `enable` command for a domain, e.g. `Fetch.enable`.
  ([\#208](https://github.com/rstudio/chromote/issues/208))

- The `$view()` method of a `ChromoteSession` will now detect when
  `chrome-headless-shell` is being used and will use the system browser
  (via [`utils::browseURL()`](https://rdrr.io/r/utils/browseURL.html))
  rather than the Chrome instance attached to chromote.
  ([\#214](https://github.com/rstudio/chromote/issues/214))

- chromote now has a hex sticker! Thank you to
  [@davidrsch](https://github.com/davidrsch) for the inspiration.
  ([\#216](https://github.com/rstudio/chromote/issues/216))

### Bug fixes

- `ChromoteSession$new()` now sets `width` and `height` using
  [Emulation.setDeviceMetricsOverride](https://chromedevtools.github.io/devtools-protocol/tot/Emulation/#method-setDeviceMetricsOverride),
  which works for all Chrome binaries and versions. This fixes an issue
  with `width` and `height` being ignored for Chrome versions 128-133.
  ([\#205](https://github.com/rstudio/chromote/issues/205))

- Fixed a bug in
  [`chromote_info()`](https://rstudio.github.io/chromote/dev/reference/chromote_info.md)
  on Windows with Powershell when no version info is returned.
  ([\#207](https://github.com/rstudio/chromote/issues/207))

- `Chromote` and `ChromoteSession` once again correctly handles
  connections to remote Chrome browsers via `ChromeRemote`. Calling
  `$close()` on a `Chromote` object connected to a remote browser no
  longer attempts to close the browser, and will now simply close the
  websocket connection to the browser. For local process, the
  `Chromote$close()` gains a `wait` argument that sets the number of
  seconds to wait for Chrome to gracefully shut down before chromote
  closes the process.
  ([\#212](https://github.com/rstudio/chromote/issues/212))

## chromote 0.4.0

CRAN release: 2025-01-24

- Chrome v132 and later no longer support [old headless
  mode](https://developer.chrome.com/blog/removing-headless-old-from-chrome).
  As such, `chromote` no longer defaults to using `--headless=old` and
  now uses `--headless` when running Chrome. You can still use the
  `chromote.headless` option or `CHROMOTE_HEADLESS` environment variable
  to configure the `--headless` flag if you’re using an older version of
  Chrome. ([\#187](https://github.com/rstudio/chromote/issues/187))

- Added
  [`chromote_info()`](https://rstudio.github.io/chromote/dev/reference/chromote_info.md),
  a new utility function to print out key information about chromote and
  Chrome. Useful when debugging chromote or reporting an issue.
  ([\#190](https://github.com/rstudio/chromote/issues/190))

- chromote now uses a consistent prefix for logs, e.g
  `{tempdir}/chrome-{id}-stdout.log` and
  `{tempdir}/chrome-{id}-stderr.log`. chromote also now uses
  `--crash-dumps-dir` to set a session-specific temp directory.
  ([\#194](https://github.com/rstudio/chromote/issues/194))

## chromote 0.3.1

CRAN release: 2024-08-30

- Fixed a typo that caused `launch_chrome()` to throw an error.
  ([\#175](https://github.com/rstudio/chromote/issues/175))

## chromote 0.3.0

CRAN release: 2024-08-29

- The headless mode used by Chrome can now be selected with the
  `chromote.headless` option or `CHROMOTE_HEADLESS` environment
  variable.

  In Chrome v128, a [new headless
  mode](https://developer.chrome.com/docs/chromium/new-headless) became
  the default. The new mode uses the same browser engine as the regular
  Chrome browser, whereas the old headless mode is built on a separate
  architecture. The old headless mode may be faster to launch and is
  still well-suited to many of the tasks for which chromote is used.

  For now, to avoid disruption, chromote defaults to using the old
  headless mode. In the future, chromote will follow Chrome and default
  to `"new"` headless mode. (And at some point, Chrome intends to remove
  the old headless mode which is now offered as [a separate
  binary](https://developer.chrome.com/blog/chrome-headless-shell).) To
  test the new headless mode, use `options(chromote.headless = "new")`
  or `CHROMOTE_HEADLESS="new"` (in `.Renviron` or via
  [`Sys.setenv()`](https://rdrr.io/r/base/Sys.setenv.html)).
  ([\#172](https://github.com/rstudio/chromote/issues/172))

## chromote 0.2.0

CRAN release: 2024-02-12

### Breaking changes

- Breaking change: `Chromote$is_active()` method now reports if there is
  an active connection to the underlying chrome instance, rather than
  whether or not that instance is alive
  ([\#94](https://github.com/rstudio/chromote/issues/94)).

### Improvements and bug fixes

- `Chromote` and `ChromoteSession` gain print methods to give you a
  snapshot of the most important values
  ([\#140](https://github.com/rstudio/chromote/issues/140)).

- `Chromote` gains a new `is_alive()` method equivalent to the old
  `is_active()` method; i.e. it reports on if there is an active chrome
  process running in the background
  ([\#136](https://github.com/rstudio/chromote/issues/136)).

- `ChromoteSession` now records the `targetId`. This eliminates one
  round-trip to the browser when viewing or closing a session. You can
  now call the `$respawn()` method if a session terminates and you want
  to reconnect to the same target
  ([\#94](https://github.com/rstudio/chromote/issues/94)).

- `ChromoteSession$screenshot()` gains an `options` argument that
  accepts a list of additional options to be passed to the Chrome
  Devtools Protocol’s [`Page.captureScreenshot`
  method](https://chromedevtools.github.io/devtools-protocol/tot/Page/#method-captureScreenshot)
  ([\#129](https://github.com/rstudio/chromote/issues/129)).

- `ChromoteSession$screenshot()` will now infer the image format from
  the `filename` extension. Alternatively, you can specify the `format`
  in the list passed to `options`
  ([\#130](https://github.com/rstudio/chromote/issues/130)).

- `--disable-gpu` is no longer included in the default Chrome arguments,
  except on windows where empirically it appears to be necessary
  (otherwise GHA check runs never terminate)
  ([\#142](https://github.com/rstudio/chromote/issues/142)).

## chromote 0.1.2

CRAN release: 2023-08-11

- Fixed [\#109](https://github.com/rstudio/chromote/issues/109): An
  error would occur when a `Chromote` object’s `$close()` method was
  called. ([\#110](https://github.com/rstudio/chromote/issues/110))

- Fixed [\#99](https://github.com/rstudio/chromote/issues/99): When the
  `$view()` method was called, recent versions of Chrome would display
  `"Debugging connection was closed. Reason: WebSocket disconnected"`.
  ([\#101](https://github.com/rstudio/chromote/issues/101))

- Fixed [\#89](https://github.com/rstudio/chromote/issues/89),
  [\#91](https://github.com/rstudio/chromote/issues/91):
  [`find_chrome()`](https://rstudio.github.io/chromote/dev/reference/find_chrome.md)
  now checks more possible binary names for Chrome or Chromium on Linux
  and Mac. (thanks [@brianmsm](https://github.com/brianmsm) and
  [@rossellhayes](https://github.com/rossellhayes),
  [\#117](https://github.com/rstudio/chromote/issues/117))

- Fixed [\#22](https://github.com/rstudio/chromote/issues/22): Added a
  new `chromote.timeout` global option that can be used to set the
  timeout (in seconds) for establishing connections with the Chrome
  session. ([\#120](https://github.com/rstudio/chromote/issues/120))

## chromote 0.1.1

CRAN release: 2022-09-07

- Update docs for CRAN
  ([\#93](https://github.com/rstudio/chromote/issues/93))

## chromote 0.1.0

CRAN release: 2022-04-19

- Initial package release
