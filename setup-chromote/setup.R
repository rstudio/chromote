# Helper for the setup-chromote GitHub Action. Called as
# `Rscript setup.R <command>`; all inputs are passed as environment variables
# (set by action.yml) so that no user input is interpolated into code.
#
# Commands:
#   install  Make sure chromote is installed.
#   detect   Locate the cache directory and, when the installed chromote
#            supports it, resolve the Chrome version to use for the cache key.
#   ensure   Download Chrome if needed and export CHROMOTE_CHROME.
#   prune    Remove cached versions other than the one in use (legacy flow).

input <- function(name, default = "") {
  value <- Sys.getenv(paste0("CHROMOTE_ACTION_", name), unset = "")
  if (nzchar(value)) value else default
}

append_line <- function(file_var, line) {
  file <- Sys.getenv(file_var, unset = "")
  if (nzchar(file)) {
    cat(line, "\n", sep = "", file = file, append = TRUE)
  } else {
    # Running outside of GitHub Actions, e.g. for local debugging
    message("[", file_var, "] ", line)
  }
}

set_output <- function(name, value) {
  append_line("GITHUB_OUTPUT", sprintf("%s=%s", name, value))
}

set_env <- function(name, value) {
  append_line("GITHUB_ENV", sprintf("%s=%s", name, value))
}

cache_dir <- function() {
  normalizePath(
    tools::R_user_dir("chromote", which = "cache"),
    mustWork = FALSE,
    winslash = "/"
  )
}

has_resolve <- function() {
  exists(
    "chrome_versions_resolve",
    envir = asNamespace("chromote"),
    inherits = FALSE
  )
}

# chrome_versions_resolve() is internal and may not exist in older releases
resolve_chrome <- function(version, binary) {
  get("chrome_versions_resolve", envir = asNamespace("chromote"))(
    version,
    binary = binary
  )
}

cmd_install <- function() {
  ref <- input("REF")
  repos <- getOption("repos")
  if (is.null(repos) || identical(unname(repos[["CRAN"]]), "@CRAN@")) {
    options(repos = c(CRAN = "https://cloud.r-project.org"))
  }

  if (nzchar(ref)) {
    message("Installing chromote from `", ref, "`")
    if (!requireNamespace("pak", quietly = TRUE)) {
      install.packages("pak")
    }
    pak::pak(ref)
  } else if (requireNamespace("chromote", quietly = TRUE)) {
    message("chromote is already installed, skipping installation")
  } else {
    message("Installing chromote from CRAN")
    install.packages("chromote")
  }

  message("chromote version: ", as.character(utils::packageVersion("chromote")))
}

cmd_detect <- function() {
  version <- input("VERSION", "latest-stable")
  binary <- input("BINARY", "chrome-headless-shell")

  set_output("cache-dir", cache_dir())

  if (!has_resolve()) {
    message(
      "chromote does not provide chrome_versions_resolve(), using the legacy cache flow"
    )
    set_output("resolve", "false")
    return(invisible())
  }

  resolved <- resolve_chrome(version, binary)
  message(
    "Resolved ",
    binary,
    " ",
    version,
    " to ",
    resolved$version,
    " for ",
    resolved$platform
  )
  set_output("resolve", "true")
  set_output("version", resolved$version)
  set_output("platform", resolved$platform)
  set_output(
    "cache-key",
    paste(
      "chromote-chrome",
      resolved$platform,
      binary,
      resolved$version,
      sep = "-"
    )
  )
}

cmd_ensure <- function() {
  # Prefer the concrete version from `detect` so the downloaded version matches
  # the cache key, even if the "latest" label moves in between.
  version <- input("RESOLVED_VERSION", input("VERSION", "latest-stable"))
  binary <- input("BINARY", "chrome-headless-shell")

  path <- chromote::chrome_versions_add(version, binary)
  path <- normalizePath(path, winslash = "/", mustWork = TRUE)

  # <cache>/chrome/<version>/<binary>-<platform>/...
  prefix <- paste0(cache_dir(), "/chrome/")
  stopifnot(startsWith(path, prefix))
  rel <- substring(path, nchar(prefix) + 1)
  parts <- strsplit(rel, "/", fixed = TRUE)[[1]]
  resolved_version <- parts[[1]]
  platform <- sub(paste0("^", binary, "-"), "", parts[[2]])

  message("Using ", binary, " ", resolved_version, " (", platform, "): ", path)

  set_env("CHROMOTE_CHROME", path)
  set_output("chrome-path", path)
  set_output("chrome-version", resolved_version)
  set_output("platform", platform)
  set_output(
    "cache-key",
    paste("chromote-chrome", platform, binary, resolved_version, sep = "-")
  )
}

cmd_prune <- function() {
  keep <- input("RESOLVED_VERSION")
  stopifnot(nzchar(keep))
  chrome_dir <- file.path(cache_dir(), "chrome")
  versions <- list.files(chrome_dir)
  drop <- setdiff(versions, keep)
  if (length(drop) > 0) {
    message("Removing cached versions: ", paste(drop, collapse = ", "))
    unlink(file.path(chrome_dir, drop), recursive = TRUE)
  }
}

command <- commandArgs(trailingOnly = TRUE)[[1]]
switch(
  command,
  install = cmd_install(),
  detect = cmd_detect(),
  ensure = cmd_ensure(),
  prune = cmd_prune(),
  stop("Unknown command: ", command)
)
