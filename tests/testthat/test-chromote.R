test_that("Chromote initializes `default_timeout` from the command timeout option", {
  skip_if_no_chromote()

  withr::local_options(chromote.timeout.command = 42)
  b <- Chromote$new()
  withr::defer(b$close())

  expect_equal(b$default_timeout, 42)

  # Sessions inherit the parent's timeout
  s <- b$new_session(wait_ = TRUE)
  withr::defer(s$close())
  expect_equal(s$default_timeout, 42)
})
