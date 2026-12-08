# Using chromote on GitHub Actions

If your R package, Shiny app, or Quarto project uses chromote in its
tests or builds, you need a Chrome-based browser on your continuous
integration (CI) runners. The `setup-chromote` GitHub Action installs
chromote, downloads the version of Chrome that you ask for, caches it
between runs, and tells chromote to use it. It works the same way on
Linux, macOS, and Windows runners.

## Quick start

Add the action to your workflow after you set up R with
[`r-lib/actions/setup-r`](https://github.com/r-lib/actions/tree/v2-branch/setup-r).
If your workflow installs your package’s dependencies with
[`r-lib/actions/setup-r-dependencies`](https://github.com/r-lib/actions/tree/v2-branch/setup-r-dependencies)
and chromote is one of them, add the action after that step instead. The
action then uses the chromote that is already installed.

``` yaml
steps:
  - uses: actions/checkout@v4
  - uses: r-lib/actions/setup-r@v2
  - uses: rstudio/chromote/setup-chromote@actions/v1
```

With no inputs, the action installs the latest stable release of
`chrome-headless-shell`. The action sets the `CHROMOTE_CHROME`
environment variable, so `ChromoteSession$new()` and anything built on
chromote, like [shinytest2](https://rstudio.github.io/shinytest2/) or
[webshot2](https://rstudio.github.io/webshot2/), uses that browser in
all later steps of the job.

## Choose a Chrome version

Use `chrome-version` to choose the version of Chrome. It accepts the
same values as the `version` argument of
[`local_chrome_version()`](https://rstudio.github.io/chromote/dev/reference/with_chrome_version.md):

``` yaml
- uses: rstudio/chromote/setup-chromote@actions/v1
  with:
    chrome-version: 133.0.6943.141
```

- A full version number, like `133.0.6943.141`, gives the most
  reproducible results. The action downloads it once and restores it
  from the cache on later runs. GitHub removes cache entries that
  haven’t been used in seven days, so you may occasionally see a fresh
  download, even with a pinned version.
- A partial version, like `133`, uses the most recent release of that
  major version.
- A label, like `latest-stable` (the default), `latest-beta`, or
  `latest`, follows Chrome’s release channels. See
  [`local_chrome_version()`](https://rstudio.github.io/chromote/dev/reference/with_chrome_version.md)
  for the full list.

Pin a full version in your regular CI checks so that a new Chrome
release can’t break your builds unexpectedly. Then follow
`latest-stable` in a [scheduled
workflow](https://docs.github.com/en/actions/writing-workflows/choosing-when-your-workflow-runs/events-that-trigger-workflows#schedule),
so you find out about problems with new releases before your users do.

By default the action installs `chrome-headless-shell`, which is much
smaller than Chrome and sufficient for most uses. Set `binary: chrome`
to use the full Chrome for Testing build instead.

## Inputs and outputs

| Input | Default | Description |
|:---|:---|:---|
| `chrome-version` | `latest-stable` | The version of Chrome to install, as described above. |
| `binary` | `chrome-headless-shell` | The binary to install: `chrome-headless-shell` or `chrome`. |
| `chromote-ref` |  | A [package reference](https://r-lib.github.io/pkgdepends/#package-references) to install chromote from, like `rstudio/chromote@main`. By default, the action installs chromote from CRAN, unless chromote is already installed. |
| `install-deps` | `true` | On Linux, install system libraries that Chrome needs, but only if they are missing. Set to `false` to skip this. |
| `cache` | `true` | Cache the downloaded Chrome binary between workflow runs. |

The action has the following outputs:

- `chrome-path`: the path to the Chrome binary, also available as
  `CHROMOTE_CHROME`.
- `chrome-version`: the version of Chrome that the action installed.
- `platform`: the Chrome for Testing platform, like `linux64` or
  `mac-arm64`.
- `cache-hit`: `true` if the action restored Chrome from the cache.

## Action versions

The examples use the floating tag `actions/v1`, which always points at
the latest version of the action. The action is versioned independently
of the chromote package, whose releases use tags like `v0.5.1`. If the
action ever changes in a backwards-incompatible way, it moves to a new
major version, like `actions/v2`.

## Troubleshooting

If Chrome fails to start on a Linux runner, the log of the action lists
the shared libraries that Chrome couldn’t find. Run the action with
`install-deps: true` (the default) to install the packages that provide
them. If the action still fails, please [open an
issue](https://github.com/rstudio/chromote/issues).

To see which browser chromote picks up in your workflow, add a step that
prints the result of
[`chromote::chromote_info()`](https://rstudio.github.io/chromote/dev/reference/chromote_info.md).
The action prints this information at the end of its run.
