test_that("resource prefixes are single safe path segments", {
  directory <- withr::local_tempdir()

  expect_error(http_add_resource_path("../up", directory), "safe URL path")
  expect_error(http_add_resource_path("a/b", directory), "safe URL path")
  expect_error(http_add_resource_path("", directory), "safe URL path")
  expect_error(
    http_add_resource_path("missing", file.path(directory, "nope")),
    "existing directory"
  )
})

test_that("resource paths are safe and registered", {
  withr::defer(http_stop())

  expect_error(http_url("/abs"), "safe relative")
  expect_error(http_url("a/../b"), "safe relative")
  expect_error(http_url("a?b"), "safe relative")
  expect_error(http_url("unknown/file.js"), "not registered")
})

test_that("registered resources get URLs on the loopback server", {
  withr::defer(http_stop())
  directory <- withr::local_tempdir()

  http_add_resource_path("dep-1.0", directory)
  url <- http_url("dep-1.0/lib/a b.js")

  expect_match(url, "^http://127\\.0\\.0\\.1:[0-9]+/dep-1\\.0/lib/a%20b\\.js$")
  expect_identical(http_start(), sub("/dep-1.0/.*$", "", url))
})
