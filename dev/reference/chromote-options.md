# chromote Options

These options and environment variables that are used by chromote.
Options are lowercase and can be set with
[`options()`](https://rdrr.io/r/base/options.html). Environment
variables are uppercase and can be set in an `.Renviron` file, with
[`Sys.setenv()`](https://rdrr.io/r/base/Sys.setenv.html), or in the
shell or process running R. If both an option or environment variable
are supported, chromote will use the option first.

- `CHROMOTE_CHROME`  
  Path to the Chrome executable. If not set, chromote will attempt to
  find and use the system installation of Chrome.

- `chromote.headless`, `CHROMOTE_HEADLESS`  
  Headless mode for Chrome. Can be `"old"` or `"new"`. See [Chrome
  Headless
  mode](https://developer.chrome.com/docs/chromium/new-headless) for
  more details.

- `chromote.disable_sandbox`, `CHROMOTE_DISABLE_SANDBOX`  
  Controls whether chromote adds `--no-sandbox` to the default Chrome
  arguments. `"auto"` (the default) detects environments where Chrome's
  sandbox may not work; `"never"` skips these checks and never adds the
  flag; and `"always"` skips these checks and always adds it. Explicit
  arguments supplied with
  [`set_chrome_args()`](https://rstudio.github.io/chromote/dev/reference/default_chrome_args.md)
  or `Chrome$new(args = ...)` are unaffected. The R option also accepts
  `TRUE` and `FALSE`, equivalent to `"always"` and `"never"`. Both
  settings accept the case-insensitive string aliases `"1"`, `"yes"`,
  and `"true"` for `"always"`, and `"0"`, `"no"`, and `"false"` for
  `"never"`.

- `chromote.timeout`  
  Default timeout (in seconds) for chromote operations. Used as the
  fallback for the scoped timeout options below when they are not set.
  Default is `10`.

- `chromote.timeout.connect`  
  Timeout (in seconds) for Chrome to launch or connect. Falls back to
  `chromote.timeout` when unset. Default is `10`.

- `chromote.timeout.command`  
  Timeout (in seconds) for Chrome DevTools Protocol commands, used to
  initialize the `default_timeout` field of a new
  [Chromote](https://rstudio.github.io/chromote/dev/reference/Chromote.md)
  object (and inherited by its `ChromoteSession`s). Falls back to
  `chromote.timeout` when unset. Default is `10`.

- `chromote.launch.echo_cmd`  
  Echo the command used to launch Chrome to the console for debugging.
  Default is `FALSE`.
