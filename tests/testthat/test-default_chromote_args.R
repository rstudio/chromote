min_chrome_arg_length <- 3 + is_inside_ci() + is_windows()

test_that("default args are retrieved", {
  expect_gte(length(default_chrome_args()), min_chrome_arg_length)
})

test_that("default args can be reset", {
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
