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
