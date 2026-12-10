test_that("with_random_port() tries expected number of ports in range", {
  min <- 2000L
  max <- 4000L
  n <- 25

  tried_ports <- c()

  try_unavailable_port <- function(port) {
    tried_ports <<- c(tried_ports, port)
    stop("Port ", port, " is unavailable.")
  }

  expect_error(
    with_random_port(
      try_unavailable_port,
      min = min,
      max = max,
      n = n
    )
  )

  expect_length(tried_ports, n)
  expect_true(all(tried_ports >= min))
  expect_true(all(tried_ports <= max))
})

test_that("with_random_port() exhaustion keeps the final attempt's message and parent", {
  fail_port <- function(port) {
    rlang::abort(
      sprintf("Detailed failure for port %d.", port),
      class = "chromote_error_launch_timeout"
    )
  }

  err <- expect_error(
    with_random_port(fail_port, min = 2000, max = 2009, n = 10),
    class = "error_no_available_port"
  )

  expect_true(rlang::cnd_inherits(err, "chromote_error_no_available_port"))
  # The final attempt's condition is kept as the parent, and its detailed
  # message replaces the generic top-level text.
  expect_s3_class(err$parent, "chromote_error_launch_timeout")
  expect_match(conditionMessage(err), "Detailed failure for port", fixed = TRUE)
})

test_that("with_random_port() stops trying for `error_stop_port_search` errors", {
  tried_ports <- c()

  try_port_with_fatal_error <- function(port) {
    tried_ports <<- c(tried_ports, port)
    rlang::abort(
      paste0("Port ", port, " is unavailable."),
      class = "error_stop_port_search"
    )
  }

  expect_error(
    with_random_port(try_port_with_fatal_error),
    class = "error_stop_port_search"
  )
  expect_length(tried_ports, 1)
})

test_that("with_random_port() returns result of `startup()`", {
  tried_ports <- c()

  accept_round_port <- function(port) {
    if (port %% 5 == 0) {
      return(port)
    }

    tried_ports <<- c(tried_ports, port)
    stop("Odd port")
  }

  port <- with_random_port(accept_round_port, n = 100)

  expect_true(port %% 5 == 0)

  if (length(tried_ports)) {
    expect_true(all(tried_ports %% 5 > 0))
  }
})

test_that("with_random_port() startup function can return NULL", {
  accept_any_port <- function(port) {
    NULL
  }

  port <- with_random_port(accept_any_port)
  expect_null(port)
})

test_that("chromote_error_class() builds the class vector", {
  expect_equal(
    chromote_error_class("thing"),
    c("chromote_error_thing", "chromote_error")
  )
  expect_equal(
    chromote_error_class("thing", legacy = TRUE),
    c("chromote_error_thing", "error_thing", "chromote_error")
  )
  expect_equal(
    chromote_error_class("child", "parent", legacy = TRUE),
    c(
      "chromote_error_child",
      "error_child",
      "chromote_error_parent",
      "error_parent",
      "chromote_error"
    )
  )
})
test_that("chromote_timeout() falls back through option tiers", {
  withr::local_options(
    chromote.timeout = NULL,
    chromote.timeout.command = NULL,
    chromote.timeout.connect = NULL
  )

  expect_equal(chromote_timeout("command"), 10)
  expect_equal(chromote_timeout("connect"), 10)
  expect_equal(chromote_timeout("command", default = 30), 30)

  withr::local_options(chromote.timeout = 25)
  expect_equal(chromote_timeout("command"), 25)
  expect_equal(chromote_timeout("connect"), 25)

  withr::local_options(chromote.timeout.command = 42)
  expect_equal(chromote_timeout("command"), 42)
  expect_equal(chromote_timeout("connect"), 25)

  withr::local_options(chromote.timeout.connect = Inf)
  expect_equal(chromote_timeout("connect"), Inf)
})

test_that("chromote_timeout() validates option values", {
  withr::local_options(chromote.timeout.command = "fast")
  expect_snapshot(error = TRUE, {
    chromote_timeout("command")
  })

  withr::local_options(chromote.timeout.command = -1)
  expect_snapshot(error = TRUE, {
    chromote_timeout("command")
  })

  withr::local_options(chromote.timeout.command = 1.5)
  expect_snapshot(error = TRUE, {
    chromote_timeout("command")
  })

  # The scoped option is validated even when a valid general option is set
  withr::local_options(
    chromote.timeout = 25,
    chromote.timeout.connect = "fast"
  )
  expect_snapshot(error = TRUE, {
    chromote_timeout("connect")
  })
})
