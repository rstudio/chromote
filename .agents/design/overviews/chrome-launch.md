# Chrome launch, cleanup, and browser ownership

This overview describes how chromote launches a local Chrome browser, how a
failed or ambiguous launch is cleaned up, and how chromote proves that the
DevTools endpoint it connected to belongs to a browser it started itself. It
is written for package maintainers and names the landed internal symbols; it
does not describe user-facing configuration, which none of this adds.

The code lives in three places:

- `R/chrome.R` — process launch, endpoint discovery, and the attempt state
  and guard (`chrome_attempt_*`).
- `R/chromote.R` — the initial connection and handshake, and the ownership
  verification hook (`verify_attempt()`).
- `R/utils.R` — the bounded candidate-port loop (`with_random_port()`).

## The problem and the ownership guarantee

Chromote asks Chrome to listen for the DevTools protocol on a local port it
selects. If some other process already holds that port, Chrome can start,
log a bind failure, and still come up serving a DevTools endpoint — in the
reported case on IPv6 at the same port, while chromote only recognizes an
IPv4 endpoint. Before the launch lifecycle described here existed, chromote
waited out its connection timeout and left the Chrome process it had spawned
running, so users could accumulate unwanted browser processes after repeated
failed launches.

Two principles shape the design:

1. **Control flow uses observable process state and protocol-level identity,
   never the wording of Chrome's log output.** Chromium's bind-failure
   message differs between POSIX (`bind() failed`) and Windows (`bind()
   returned an error`), the operating-system suffix is not stable, and
   Chrome can remain alive after the failure. Logs remain attached to errors
   as diagnostic detail, but no retry decision depends on matching their
   text.
2. **Chromote only ever controls a browser it spawned.** Before ownership is
   established, interaction with the endpoint is limited to a single
   read-only identity request. Cleanup affects only the process and
   connection the current attempt created; a pre-existing or unrelated
   browser is never signaled, closed, or sent commands.

## Fixed ports and the `$view()` origin allowlist

Chromote keeps using fixed `127.0.0.1` candidate ports and passes Chrome
exactly `--remote-allow-origins=http://127.0.0.1:<port>`. This is not an
incidental detail of the launch command:

- `$view()` opens a DevTools frontend page for the session. The frontend
  page opens a WebSocket back to the debugging server, and Chrome validates
  that handshake's `Origin` header against `--remote-allow-origins`.
  Chromote passes exactly `--remote-allow-origins=http://127.0.0.1:<port>` —
  the frontend page's localhost origin — and Chrome, including the tested
  Chrome 128, rejects a viewer-style WebSocket handshake when the exact
  allowlist is removed.
- The allowlist must be supplied as a launch argument, before Chrome starts,
  so the port must be known in advance. Chrome-selected ports
  (`--remote-debugging-port=0`) would remove allocation races but cannot
  supply the allowlist's port and are not a drop-in replacement.
- A wildcard allowlist (`--remote-allow-origins=*`) would avoid the
  fixed-port constraint by weakening browser security; that tradeoff is
  rejected.
- The exact allowlist is exercised end to end by the managed Chrome 128
  coverage (see "Test seams" below), which launches and connects under
  Chrome 128 with these arguments; the launch-argument tests additionally
  assert the exact allowlist string. Chrome 128's rejection of a
  viewer-style WebSocket handshake without the exact allowlist is the
  historical motivation for keeping fixed ports (see #256), not something
  the current tests reproduce.

General IPv6 DevTools endpoint support is out of scope: an attempt whose
browser advertises only an IPv6 endpoint is treated like any other attempt
that fails to serve a usable IPv4 endpoint — cleaned up and retried on a
fresh candidate.

## One launch attempt

An *attempt* is everything chromote does for a single candidate port:
spawning the process, discovering its DevTools endpoint, and — for the
default local path — loading the protocol, completing the initial WebSocket
handshake, and verifying ownership. The attempt records what it created in a
small environment from `chrome_attempt_new()` (`armed`, `process`, `ws`,
`loop`), filled in by `chrome_attempt_register_process()`,
`chrome_attempt_register_ws()`, and `chrome_attempt_register_loop()`.

The guard `with_chrome_attempt(attempt, code)` wraps the attempt body and
installs an `on.exit()` cleanup: if the attempt fails, is interrupted, or
exits any other way before `chrome_attempt_disarm()`, `chrome_attempt_cleanup()`
runs. The guard is armed for every spawned attempt — the process is
registered immediately after `processx::process$new()` succeeds — and is
disarmed only after the connection and ownership verification have
succeeded. Cleanup is idempotent and does nothing once disarmed.

The lifecycle of one attempt on the default local path
(`Chromote$new()` → `private$initialize_attempt()`):

1. **Candidate selection.** `with_random_port(n = 10)` picks a fresh random
   candidate (excluding unsafe ports) and runs the attempt under its
   existing retry loop. There is no second retry loop anywhere else.
2. **Listener preflight.** `port_has_listener()` probes the candidate
   before Chrome is spawned (below).
3. **Process creation.** `launch_chrome_impl()` spawns the browser with
   `processx::process(supervise = TRUE)`, stdout/stderr redirected to log
   files, and registers the process on the attempt. A process-creation
   failure is fatal to the port search (below).
4. **Endpoint discovery.** The launch loop polls the process's stderr for
   the `DevTools listening on ws://...:<port>` line, requires the port in
   the line to match the candidate, and confirms the endpoint responds via
   `chrome_protocol_endpoint_ready()` (the `/json/protocol` fetch).
5. **Protocol load.** `from_json()` (of the `/json/protocol` URL) and
   `process_protocol()` build the domain methods, which are grafted onto the
   `Chromote` object while the connection is being established.
6. **Initial WebSocket handshake.** `connect()` opens the WebSocket in the
   attempt's fresh child loop and registers it on the attempt;
   `self$wait_for(p)` then waits for the handshake to complete.
7. **Ownership verification.** `private$verify_attempt()` runs one read-only
   `SystemInfo.getProcessInfo` request (below). This runs before default
   event listeners are registered and before any CDP command other than the
   read-only identity request is sent to the browser. (Endpoint discovery
   and the handshake above use plain HTTP fetches and the WebSocket
   connection itself; the identity request is the only protocol command
   sent before ownership is established.)
8. **Success finalization.** `register_default_event_listeners()` runs, the
   `protocol` binding is locked, and `chrome_attempt_disarm()` hands the
   process and connection over to the resulting `Chrome`/`Chromote`
   objects. A successful attempt leaves the browser alive and managed.

The child loop (`later::create_loop(parent = current_loop())`) is created
per attempt and registered on it. Non-obvious integration rule: the
ownership request (like `connect()` itself) must be created inside
`with_loop(private$child_loop, ...)` — a command promise created outside the
child-loop context is scheduled on the wrong loop and `wait_for()`
deadlocks.

Two entry points share this lifecycle:

- `Chromote$new()` with no `browser` argument runs the loop itself, so one
  attempt covers process creation *and* connection. Inside the attempt it
  calls `launch_chrome_impl()` for the loop's candidate port and wraps the
  result in `ChromeLaunched`, an unexported `Chrome` subclass. The subclass
  has the same class vector as a plain `Chrome` and shares
  `Chrome$initialize()`'s field assignments through `private$adopt()`, so
  the public `Chrome$new()` signature carries no internal argument.
- `launch_chrome()`, used by a direct `Chrome$new()`, wraps each candidate
  port in its own attempt, so a process that never serves an endpoint is
  cleaned up before the next port even though the connection is not part of
  that attempt.

A *supplied* browser (`Chromote$new(browser = ...)`) is always a single
attempt: there is no process-creation loop. A supplied local browser's
process is registered for cleanup; a supplied remote browser registers
nothing.

## Failure taxonomy: retryable vs fatal

`with_random_port()` retries generic errors on a fresh candidate and stops
on the classes in `stop_on` (`error_stop_port_search`,
`system_command_error`). The launch path's classes sort as follows:

**Retryable (next candidate port):**

- `chromote_error_port_occupied` — the preflight found a listener; Chrome is
  never spawned for that candidate.
- Generic errors from the connection phase — protocol-fetch failures and
  WebSocket-handshake failures — fail the attempt without a `stop_on`
  class, so `with_random_port()` retries them on the next candidate.
- `chromote_error_launch_timeout` — the process stays alive but never
  serves a usable IPv4 DevTools endpoint within the connect timeout,
  including the IPv6-only endpoint case: an IPv6 `DevTools listening` line
  fails the port-match check during endpoint discovery and the poll times
  out into this error. The error carries the browser's stderr log path (and
  the stdout path when non-empty) so an exhausted search can still show
  them.
- `chromote_error_browser_ownership` — the ownership check did not confirm
  the endpoint's browser process (below). Deliberately carries no
  `stop_port_search` class, so the mismatch participates in the same
  bounded retry and cleanup lifecycle as the other ambiguous launch
  failures.

**Fatal (port search stops immediately):**

- Process-creation failure — `process$new()` raising is converted to a
  `chromote_error_stop_port_search` error whose parent is the original
  processx error (the informative leaf is kept). The port did not cause it,
  so retrying cannot help.
- `chromote_error_browser_relaunch` (+ `chromote_error_stop_port_search`) —
  the spawned process exited but `chrome_wait_for_debug_port()` finds a
  browser on the port: the browser relaunched itself and a child chromote
  did not launch now serves the port. Retrying would orphan more browsers,
  so this stops with advice (e.g. `--edge-skip-compat-layer-relaunch` for
  Edge).
- Any other early exit — the process is gone and no browser serves the
  port, regardless of what its logs look like. The error is a
  `chromote_error_stop_port_search` carrying the detailed message: whether
  `chrome_verify()` finds Chrome runnable, sandbox remediation advice when
  the logs match known sandbox failures, the stderr log path *and contents*,
  and the stdout path. A bind-shaped message in an exited process changes
  nothing; retrying a persistent non-port failure ten times would only
  replace the real error with a generic one.

When all ten candidates are exhausted, `with_random_port()` signals
`chromote_error_no_available_port` (legacy class `error_no_available_port`
retained) whose top-level message is the final attempt's `conditionMessage()`
and whose `parent` is the final attempt's condition. The final detailed
launch error and its browser logs therefore stay visible instead of being
replaced by "Cannot find an available port". (Because the wrapper takes the
final condition both as its message and as its parent, the detail appears
twice in rendered output — once in the message and once under rlang's
"Caused by".)

## Listener preflight: reduce conflicts, don't eliminate races

`port_has_listener(port)` opens a short client `socketConnection()`
to `127.0.0.1:<port>` (0.5 s timeout) and always closes a successful probe
connection. An established connection means the candidate is occupied and
`launch_chrome_impl()` aborts with `chromote_error_port_occupied` before
`process$new()` is ever called. Any failure to establish a connection leaves
the candidate eligible.

This is a probe, not a reservation: chromote deliberately does not bind or
listen on the port to hold it. Another process can claim the port between
the probe and Chrome's bind, which is exactly why the probe is composed
inside the retryable attempt rather than treated as proof the port is free.
Preflight reduces the common conflict (including the reported case of a
user-reserved port) without promising exclusivity. The retry tolerates this
race only for a browser that stays alive: once the spawned process has
exited, the attempt is fatal (browser-relaunch or stop-port-search)
regardless of any bind-shaped text in its logs, as recorded in the failure
taxonomy above.

Bind-failure log text is deliberately excluded from control flow for the
reasons given under "The problem" above; it remains valuable as diagnostic
detail attached to errors.

## The attempt guard and deterministic cleanup

`chrome_attempt_cleanup()` — reached through the `with_chrome_attempt()`
guard — cleans up exactly what the attempt registered, and nothing else:

- Close the attempt's own WebSocket, but only while it is connecting or open
  (`readyState` 0 or 1).
- If the registered process is still alive: SIGTERM, wait
  `chrome_attempt_term_grace` (2000 ms), then kill if still alive.
- Descendants of the process are recorded before the SIGTERM (while a wrapper
  launcher is still alive to be asked) as `ps` handles, which include process
  creation time so a recycled PID is never killed. Any still running after the
  steps above are killed, covering a wrapper that exits on SIGTERM while its
  child ignores it. Best effort: skipped when `ps` is unavailable.
- Always wait `chrome_attempt_reap_wait` (1000 ms) on the process handle,
  even for a process that already exited, so every attempt leaves no
  unreaped process behind.
- Destroy the attempt's own child loop.

Each step is isolated in `try()` so one failure cannot skip the rest or mask
the error that ended the attempt. Cleanup never sends `Browser.close` or any
other CDP command: the endpoint is not yet known to belong to the process
chromote started, and a controlling command is precisely what the ownership
guarantee forbids. This is also why cleanup works from the process handle
directly rather than through the protocol.

## Ownership verification before control

`private$verify_attempt()` runs after the WebSocket handshake and before
default event listeners are registered — the last gate before chromote takes
control of the browser.

- **Local browsers only.** `ChromeRemote` and any other non-local browser
  return from the hook immediately: chromote has no spawned process to
  compare against, no PID check runs, and nothing is sent. Remote browsers
  are never locally terminated.
- **One read-only request.** The hook sends exactly
  `SystemInfo.getProcessInfo`, inside `with_loop(private$child_loop, ...)`
  (see the child-loop rule above). The command is only supported on the
  *browser* target, so where it is sent depends on the session mode:
  - Multi-session (the default): the session's own connection is the browser
    target, so the request goes through the protocol binding,
    `private$request_process_info()`.
  - Single-session (`multi_session = FALSE`): the session's own connection is a
    page target (chosen from `/json` by `page_target_ws_url()`), which rejects
    the command. `private$request_process_info_from_browser_target()` opens a
    short-lived connection to the `/json/version` browser target, sends the
    same one request as raw JSON, and closes the connection before returning,
    success or not. Its answer feeds the same PID checks below.
- **Expected vs observed PID.** The expected PID is
  `browser$get_process()$get_pid()` from processx. The observed PID comes
  from `chromote_browser_pid_from_process_info()`: Chrome reports the
  browser entry as `{type: "browser", id: <OS pid>, cpuTime}` — there is no
  `osProcessId` field in current Chrome output. The helper prefers
  `osProcessId` if a future schema adds it, and otherwise uses the browser
  entry's `id`. On real desktop Chrome from 128 through current versions the
  browser entry's `id` equals the processx PID exactly.
- **Equal, or a descendant of the spawned process.** Ownership holds when
  the observed PID equals the expected PID. When it differs, `pid_is_descendant()`
  walks the spawned process's tree with the suggested `ps` package
  (`ps::ps_children()`, level by level, capped at four levels so the walk is
  bounded and cycle-safe); an observed PID found among the descendants also
  verifies ownership, so wrapper launchers such as `xvfb-run`, which start the
  browser as a child of the process chromote spawned, keep working. The walk
  runs only after an equality mismatch, so the common path never touches `ps`.
  If `ps` is not installed, the expected process is gone, the walk errors, or
  the observed PID is not in the tree, the strict mismatch failure below
  applies unchanged. A foreign endpoint is never a descendant of the process
  chromote spawned, so descendant acceptance does not weaken the guarantee.
- **Availability from the fresh protocol.** The hook checks
  `self$protocol$SystemInfo` — the attempt's own freshly fetched protocol —
  not the grafted `self$SystemInfo` binding, because a failed prior
  attempt's grafted domain bindings are not removed from the object and
  could name a stale method.
- **Failure is a retryable ownership error.** Any problem — request error,
  command timeout, unavailable domain, missing, multiple, or unusable
  browser entries, or a PID that is neither equal to nor a descendant of
  the expected PID — signals `chromote_ownership_error()`,
  producing class `chromote_error_browser_ownership` (+ `chromote_error`)
  with fields `expected_pid`, `observed_pid` (when known), and `parent` (the
  underlying request error, when any). No `stop_port_search` class is
  attached, so the mismatch participates in the same bounded retry and
  cleanup lifecycle as other ambiguous launch failures.

**Mismatch safety.** An ownership mismatch (an observed PID that is neither the
spawned process nor one of its descendants) means the endpoint belongs to a
browser chromote did not start. The only allowed response is to close
chromote's own WebSocket and let the guard reap the process chromote itself
spawned (which by definition is not serving that endpoint). No
`Browser.close`, session creation, event registration, or any other
controlling command is ever sent to the unverified endpoint; the read-only
identity request is the single exception to that rule, and it is sent before
ownership is established, never after a mismatch is detected.

## Final diagnostics contract

Whatever ends the port search, the user sees the real cause:

- Exhausted retries keep class `chromote_error_no_available_port`, take the
  final attempt's detailed message as their own, and keep the final
  condition as `parent`, including browser log paths.
- Fatal early exits keep their full diagnostic payload (sandbox advice,
  verify status, stderr path and contents, stdout path) and are never
  wrapped as unavailable-port errors.
- Ownership errors name both the PID chromote launched and, when known, the
  PID the endpoint reported, and keep the underlying request error as
  parent.

## Test seams and coverage

`tests/testthat/helper-launch-attempt.R` provides deterministic fakes; no
test depends on platform-specific Chrome log wording:

- `fake_process()` — a processx stand-in recording every call (`is_alive`,
  `signal`, `kill`, `wait`), with configurable liveness, SIGTERM behavior,
  stderr/stdout log content, `DevTools listening` line, and PID.
  `fake_process_actions()` reduces the recording to the stop/reap calls.
- `fake_websocket()` — a WebSocket stand-in recording sent commands and
  closure; `respond =` maps received CDP commands to results, with
  `default_cdp_responder()` answering `SystemInfo.getProcessInfo` with the
  fake process's PID, `fake_cdp_error()` producing CDP error responses, and
  `NULL` leaving a command unanswered (to drive chromote's own timeouts).
- `fake_protocol_spec(system_info =)` toggles the `SystemInfo` domain.
- `local_fake_local_chrome()` wires the fakes through the real launch path
  by mocking process creation, `chrome_protocol_endpoint_ready()`,
  `fromJSON()`, `from_json()`, the `WebSocket` constructor,
  and `CHROMOTE_CHROME`; it mocks `port_has_listener()` to FALSE by
  default so tests that want real preflight behavior opt in explicitly.

Key regression coverage: `tests/testthat/test-chrome-launch.R` covers
preflight against a real local listener (using `serverSocket()` where
available, with a skip guard), occupied candidates skipped without spawning,
the IPv6-endpoint race shape with cleanup and retry, a persistent non-port
early exit stopping after one spawn with its diagnostics, a bind-looking
message in an exited process remaining fatal, and exhausted retries keeping
the final message and parent. `tests/testthat/test-chromote.R` covers the
attempt lifecycle (successful attempt leaves the process alive and the guard disarmed; every failure mode
cleans up; no CDP command reaches a failed or unverified endpoint), the
ownership lifecycle (matching PID completes initialization; a browser PID
that is a descendant of the spawned process also completes initialization
with one identity request and no cleanup; a mismatch outside the tree, or
any mismatch without `ps`, retries on a fresh candidate and only then takes
control; a persistent mismatch exhausts the bound with every process reaped
and only the identity request ever sent; a supplied local browser fails its
single attempt safely; a remote browser sends nothing), the stale-grafted-
binding case, the parser unit tests, and unit tests of `pid_is_descendant()`
(depth bound, cycles, `ps` unavailable, walk errors, and a real child
process). The tree-walk tests mock the internal `ps_available()` and
`process_child_pids()` helpers. A real-desktop test compares the CDP browser
PID with the processx PID on the running platform, and managed Chrome 128
coverage in `tests/testthat/test-manage.R` exercises the older browser end
to end.
