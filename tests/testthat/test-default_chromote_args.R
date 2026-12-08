min_chrome_arg_length <- 3 + is_inside_ci() + is_windows()

local_sandbox_policy <- function(value = "auto", .env = parent.frame()) {
  withr::local_options(
    chromote.disable_sandbox = value,
    .local_envir = .env
  )
  withr::local_envvar(
    CHROMOTE_DISABLE_SANDBOX = NULL,
    .local_envir = .env
  )
}

test_that("default args are retrieved", {
  local_sandbox_policy()
  expect_gte(length(default_chrome_args()), min_chrome_arg_length)
})

test_that("default args can be reset", {
  local_sandbox_policy()
  # safety
  cur_args <- get_chrome_args()
  on.exit(
    {
      set_chrome_args(cur_args)
    },
    add = TRUE
  )

  reset_chrome_args()

  # Exists
  expect_gte(length(get_chrome_args()), min_chrome_arg_length)

  # Remove
  set_chrome_args(NULL)
  expect_equal(length(get_chrome_args()), 0)
  expect_gte(length(default_chrome_args()), min_chrome_arg_length)

  # Reset
  reset_chrome_args()
  expect_gte(length(get_chrome_args()), min_chrome_arg_length)

  # Remove
  set_chrome_args(character(0))
  expect_equal(length(get_chrome_args()), 0)
})

test_that("default args can be overwritten", {
  local_sandbox_policy()
  # safety
  cur_args <- get_chrome_args()
  on.exit(
    {
      set_chrome_args(cur_args)
    },
    add = TRUE
  )

  reset_chrome_args()

  expect_gte(length(get_chrome_args()), min_chrome_arg_length)

  set_chrome_args(c("hello", "goodbye"))
  expect_equal(length(get_chrome_args()), 2)
})

test_that("type checking", {
  local_sandbox_policy()
  # safety
  cur_args <- get_chrome_args()
  on.exit(
    {
      set_chrome_args(cur_args)
    },
    add = TRUE
  )

  expect_error(set_chrome_args(NA))
  expect_error(set_chrome_args(NaN))
  expect_error(set_chrome_args(1:10))
})

local_flag_conditions <- function(
  ci = FALSE,
  windows = FALSE,
  linux = TRUE,
  root = FALSE,
  missing_user = FALSE,
  container = FALSE
) {
  local_sandbox_policy(.env = parent.frame())
  local_mocked_bindings(
    is_inside_ci = function() ci,
    is_windows = function() windows,
    is_linux = function() linux,
    is_root_user = function() root,
    is_missing_linux_user = function() missing_user,
    is_inside_container = function() container,
    .package = "chromote",
    .env = parent.frame()
  )
}

test_that("--no-sandbox is added when running as root or in a container", {
  local_flag_conditions()
  expect_false("--no-sandbox" %in% default_chrome_args())

  local_flag_conditions(container = TRUE)
  expect_contains(default_chrome_args(), "--no-sandbox")

  local_flag_conditions(root = TRUE)
  expect_contains(default_chrome_args(), "--no-sandbox")

  local_flag_conditions(missing_user = TRUE)
  expect_contains(default_chrome_args(), "--no-sandbox")

  local_flag_conditions(ci = TRUE)
  expect_contains(default_chrome_args(), "--no-sandbox")
})

test_that("--disable-dev-shm-usage is added on Linux and on CI", {
  local_flag_conditions()
  expect_contains(default_chrome_args(), "--disable-dev-shm-usage")

  local_flag_conditions(linux = FALSE)
  expect_false("--disable-dev-shm-usage" %in% default_chrome_args())

  local_flag_conditions(linux = FALSE, ci = TRUE)
  expect_contains(default_chrome_args(), "--disable-dev-shm-usage")
})

test_that("sandbox policy overrides automatic detection", {
  local_flag_conditions(
    ci = TRUE,
    root = TRUE,
    missing_user = TRUE,
    container = TRUE
  )
  withr::local_options(chromote.disable_sandbox = "never")
  expect_false("--no-sandbox" %in% default_chrome_args())

  local_flag_conditions()
  withr::local_options(chromote.disable_sandbox = "always")
  expect_contains(default_chrome_args(), "--no-sandbox")
})

test_that("explicit sandbox policies skip automatic detection", {
  local_sandbox_policy("never")
  local_mocked_bindings(
    # CI is also consulted independently for --disable-dev-shm-usage.
    is_inside_ci = function() FALSE,
    is_missing_linux_user = function() {
      stop("missing-user detection was called")
    },
    is_root_user = function() stop("root detection was called"),
    is_inside_container = function() stop("container detection was called"),
    .package = "chromote",
    .env = parent.frame()
  )

  expect_false("--no-sandbox" %in% default_chrome_args())

  withr::local_options(chromote.disable_sandbox = "always")
  expect_contains(default_chrome_args(), "--no-sandbox")
})

test_that("sandbox policy accepts canonical values and boolean aliases", {
  expect_identical(normalize_chrome_disable_sandbox("auto"), "auto")
  expect_identical(normalize_chrome_disable_sandbox("never"), "never")
  expect_identical(normalize_chrome_disable_sandbox("always"), "always")

  for (value in c("0", "no", "false", " NO ", "FALSE")) {
    expect_identical(normalize_chrome_disable_sandbox(value), "never")
  }
  for (value in c("1", "yes", "true", " YES ", "TRUE")) {
    expect_identical(normalize_chrome_disable_sandbox(value), "always")
  }

  expect_identical(normalize_chrome_disable_sandbox(FALSE), "never")
  expect_identical(normalize_chrome_disable_sandbox(TRUE), "always")
})

test_that("sandbox policy option takes precedence over its environment variable", {
  local_sandbox_policy(NULL)
  expect_identical(chrome_disable_sandbox(), "auto")

  withr::local_envvar(CHROMOTE_DISABLE_SANDBOX = "always")
  expect_identical(chrome_disable_sandbox(), "always")

  withr::local_options(chromote.disable_sandbox = "never")
  expect_identical(chrome_disable_sandbox(), "never")

  withr::local_options(chromote.disable_sandbox = NULL)
  expect_identical(chrome_disable_sandbox(), "always")
})

test_that("invalid sandbox policies fail with a configuration error", {
  expect_snapshot(error = TRUE, {
    normalize_chrome_disable_sandbox("sometimes")
  })
  expect_snapshot(error = TRUE, {
    normalize_chrome_disable_sandbox("")
  })
  expect_snapshot(error = TRUE, {
    normalize_chrome_disable_sandbox(NA_character_)
  })
  expect_snapshot(error = TRUE, {
    normalize_chrome_disable_sandbox(NA)
  })
  expect_snapshot(error = TRUE, {
    normalize_chrome_disable_sandbox(0)
  })
  expect_snapshot(error = TRUE, {
    normalize_chrome_disable_sandbox(1)
  })
  expect_snapshot(error = TRUE, {
    normalize_chrome_disable_sandbox(c("auto", "never"))
  })

  local_sandbox_policy(NULL)
  withr::local_envvar(CHROMOTE_DISABLE_SANDBOX = "sometimes")
  expect_snapshot(error = TRUE, {
    chrome_disable_sandbox()
  })
})
