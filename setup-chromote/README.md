# setup-chromote

A GitHub Action that installs [chromote](https://rstudio.github.io/chromote/), downloads a
[Chrome for Testing](https://googlechromelabs.github.io/chrome-for-testing/) binary,
caches it between runs, and sets `CHROMOTE_CHROME` so chromote uses it by default.
It works on Linux, macOS and Windows, because chromote picks the right platform.

Run it **after** setting up R. If your package depends on chromote, you can also run it after `r-lib/actions/setup-r-dependencies`, and the action will reuse the installed chromote:

```yaml
steps:
  - uses: actions/checkout@v4
  - uses: r-lib/actions/setup-r@v2
  - uses: rstudio/chromote/setup-chromote@actions/v1
    # with:
    #   chrome-version: 133.0.6943.141
```

## Versioning

The example uses the floating tag `actions/v1`, which tracks the latest version of the action.
It is independent of chromote's package releases, which use tags like `v0.5.1`.
Breaking changes to the action move to a new major version, like `actions/v2`.

## Inputs

| Input | Default | Description |
| --- | --- | --- |
| `chrome-version` | `latest-stable` | A full version (`133.0.6943.141`), partial version (`133`), or label (`latest-stable`, `latest-beta`, `latest`, ...). Pin a full version for the most reproducible builds and the best cache hit rate. See `?chromote::local_chrome_version`. |
| `binary` | `chrome-headless-shell` | `chrome-headless-shell` or `chrome` (full Chrome for Testing). |
| `chromote-ref` | | Install chromote from this [package reference](https://r-lib.github.io/pkgdepends/#package-references) (e.g. `rstudio/chromote@main`) instead of CRAN. By default chromote is installed from CRAN only if it is missing. |
| `install-deps` | `true` | On Linux, if the Chrome binary has unresolved shared libraries, install the packages listed in [`linux-deps.txt`](linux-deps.txt). The action fails with the missing library names if that doesn't fix it. |
| `cache` | `true` | Cache the downloaded binary. |

## Outputs

`chrome-path`, `chrome-version`, `platform`, and `cache-hit`.

## Caching

The cache key contains the platform, binary and the *resolved* Chrome version, so
`latest-stable` gets a new cache entry when a new stable release ships, while a pinned
version is downloaded once and then always restored from the cache.

See the [Using chromote on GitHub Actions](https://rstudio.github.io/chromote/articles/github-actions.html) article for more details.
