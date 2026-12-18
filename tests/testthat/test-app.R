# Shiny apps in their own process, and the values that cross to them.

test_that("an app runs in its own process, until its widget is closed", {
  skip_on_cran()
  skip_if_not_installed("callr")
  skip_if_not_installed("shiny")
  skip_if_not_installed("htmlwidgets")
  # The app's process loads this package as installed: its bridge, and the
  # example app, are those of the installed version.
  directory <- system.file(
    "examples",
    "notebook-app",
    package = "jupyter.htmlwidgets"
  )
  skip_if_not(nzchar(directory), "The installed package has no example app.")

  app <- run_app(directory)
  withr::defer(if (!app$is_closed()) app$close())
  expect_s3_class(app, "AppWidget")
  expect_true(app$process$is_alive())
  expect_match(app$htmlwidget$x$url, "^http://127.0.0.1:\\d+/$")

  page <- readLines(app$htmlwidget$x$url, warn = FALSE)
  expect_true(any(grepl("notebook-bridge.js", page, fixed = TRUE)))

  process <- app$process
  app$close()
  process$wait(5000)
  expect_false(process$is_alive())
})

test_that("an app that fails to start is an error", {
  skip_on_cran()
  skip_if_not_installed("callr")
  skip_if_not_installed("shiny")
  skip_if_not_installed("htmlwidgets")
  directory <- withr::local_tempdir()
  writeLines('stop("broken")', file.path(directory, "app.R"))
  expect_error(run_app(directory, timeout = 20), "failed to start")
})

test_that("values set in cells go to all views, and later ones", {
  skip_if_not_installed("htmlwidgets")
  kernel <- local_live_kernel()
  # A widget as run_app() makes, without a process.
  process <- list(is_alive = function() FALSE)
  app <- AppWidget$new(app_htmlwidget("http://127.0.0.1:1/", 400), process)
  withr::defer(app$close())
  hera::display(app)
  comm <- open_view(kernel, app$id)

  app$set(n = 42L, label = "hello")
  customs <- function(comm) {
    data <- lapply(kernel$sent(comm), function(m) m$data)
    Filter(function(d) identical(d$method, "custom"), data)
  }
  sent <- customs(comm)
  expect_length(sent, 2L)
  expect_identical(sent[[1]]$type, "jupyter-notebook-value")
  expect_identical(
    sent[[1]]$message,
    list(id = app$element_id, name = "n", value = 42L)
  )

  later <- open_view(kernel, app$id)
  expect_length(customs(later), 2L)
  expect_error(app$set(1), "must be named")
})

test_that("exposed values arrive as the app's inputs", {
  skip_if_not_installed("htmlwidgets")
  kernel <- local_live_kernel()
  process <- list(is_alive = function() FALSE)
  app <- AppWidget$new(app_htmlwidget("http://127.0.0.1:1/", 400), process)
  withr::defer(app$close())
  hera::display(app)
  comm <- open_view(kernel, app$id)

  # As the binding sets them, from the app's page.
  kernel$frontend_send(
    comm,
    list(method = "input", name = paste0(app$element_id, "_n"), value = 7L)
  )
  expect_identical(app$inputs$n, 7L)
})

test_that("over a socket, R values cross both ways, with no page", {
  skip_on_cran()
  skip_if_not_installed("callr")
  skip_if_not_installed("shiny")
  skip_if_not_installed("htmlwidgets")
  skip_if_not_installed("later")
  directory <- system.file(
    "examples",
    "socket-app",
    package = "jupyter.htmlwidgets"
  )
  skip_if_not(nzchar(directory), "The installed package has no example app.")

  app <- run_app(directory, transport = "socket")
  withr::defer(if (!app$is_closed()) app$close())

  # As the kernel's event loop would, between cells.
  wait_for <- function(condition) {
    deadline <- Sys.time() + 20
    while (!isTRUE(condition()) && Sys.time() < deadline) {
      later::run_now(0.1)
    }
    expect_true(condition())
  }

  wait_for(function() identical(app$inputs$rows, 3L))

  data <- data.frame(
    when = as.Date("2026-12-18") + 0:4,
    kind = factor(c("a", "b", "a", "c", "b"))
  )
  app$set(data = data)
  wait_for(function() identical(app$inputs$rows, 5L))
  expect_identical(app$inputs$classes, c(when = "Date", kind = "factor"))

  process <- app$process
  app$close()
  process$wait(5000)
  expect_false(process$is_alive())
})
