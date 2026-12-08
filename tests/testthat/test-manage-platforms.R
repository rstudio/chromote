skip_on_cran()

test_that("chrome_platforms includes all Chrome for Testing platforms", {
  expect_setequal(
    chrome_platforms,
    c("mac-arm64", "mac-x64", "linux-arm64", "linux64", "win32", "win64")
  )
})

test_that("guess_platform() detects known platforms", {
  expect_platform <- function(sysname, machine, expected) {
    expect_equal(
      guess_platform(sys_info = c(sysname = sysname, machine = machine)),
      expected
    )
  }

  expect_platform("Linux", "x86_64", "linux64")
  expect_platform("Linux", "x86-64", "linux64")
  expect_platform("Linux", "aarch64", "linux-arm64")
  expect_platform("Darwin", "x86_64", "mac-x64")
  expect_platform("Darwin", "arm64", "mac-arm64")
  expect_platform("Windows", "x86_64", "win64")
  expect_platform("Windows", "x86", "win32")

  expect_error(
    expect_platform("SunOS", "sparc", NA),
    'Chrome is not available for "SunOS"'
  )
})

test_that("relative executable paths are defined for every platform", {
  expected_dirs <- paste0("chrome-", chrome_platforms)

  for (platform in chrome_platforms) {
    exe <- chrome_relative_exe("chrome", platform)
    expect_equal(
      chrome_platform_dir("chrome", platform),
      expected_dirs[expected_dirs == paste0("chrome-", platform)]
    )

    if (platform %in% c("mac-x64", "mac-arm64")) {
      expect_match(
        exe,
        "Google Chrome for Testing.app/Contents/MacOS",
        fixed = TRUE
      )
    } else {
      expect_equal(
        basename(exe),
        switch(platform, win32 = , win64 = "chrome.exe", "chrome")
      )
    }
  }

  expect_equal(
    chrome_relative_exe("chrome-headless-shell", "linux-arm64"),
    file.path("chrome-headless-shell-linux-arm64", "chrome-headless-shell")
  )
  expect_equal(
    chrome_relative_exe("chromedriver", "linux-arm64"),
    file.path("chromedriver-linux-arm64", "chromedriver")
  )
})

test_that("chrome_version_history_url() maps platforms to VersionHistory identifiers", {
  expect_match(
    chrome_version_history_url(platform = "linux-arm64"),
    "platforms/linux/channels/stable/versions",
    fixed = TRUE
  )
  expect_match(
    chrome_version_history_url(platform = "linux64"),
    "platforms/linux/channels/stable/versions",
    fixed = TRUE
  )
  expect_match(
    chrome_version_history_url(platform = "mac-arm64"),
    "platforms/mac_arm64/channels/stable/versions",
    fixed = TRUE
  )
})
