on_cran <- !isTRUE(as.logical(Sys.getenv("NOT_CRAN", "false")))

# Disable cli progress output (e.g. the `Downloading chrome...` step during
# binary installs). cli writes progress directly to the terminal, so it would
# otherwise pollute the test reporter's output.
withr::local_options(
  cli.progress_handlers = character(0),
  .local_envir = globalenv()
)

if (!on_cran) {
  has_chromote_envvar <- !identical(Sys.getenv("CHROMOTE_CHROME"), "")

  if (!has_chromote_envvar) {
    local_chrome_version("latest-stable", "chrome", quiet = TRUE)
  }
}
