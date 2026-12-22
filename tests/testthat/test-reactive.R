# Widgets in Shiny's reactivity: inputs as reactive values, and reactive
# widgets. Inputs arrive from the mock frontend, as from a page.

send_input <- function(kernel, comm, widget, name, value, priority = NULL) {
  kernel$frontend_send(
    comm,
    list(
      method = "input",
      name = paste0(widget$element_id, "_", name),
      value = value,
      priority = priority
    )
  )
}

test_that("observers that read an input run when it arrives", {
  skip_if_not_installed("shiny")
  kernel <- local_live_kernel()
  widget <- as_widget(fake_htmlwidget())
  withr::defer(widget$close())
  hera::display(widget)
  comm <- open_view(kernel, widget$id)

  seen <- list()
  observer <- shiny::observe({
    seen <<- c(seen, list(widget$inputs$zoom))
  })
  withr::defer(observer$destroy())
  flush_run()
  expect_identical(seen, list(NULL))

  send_input(kernel, comm, widget, "zoom", 3L)
  expect_identical(seen, list(NULL, 3L))

  # The same value again is skipped, unless it is an event.
  send_input(kernel, comm, widget, "zoom", 3L)
  expect_length(seen, 2L)
  send_input(kernel, comm, widget, "zoom", 3L, priority = "event")
  expect_length(seen, 3L)

  # Other inputs don't run it.
  send_input(kernel, comm, widget, "bounds", list(north = 1))
  expect_length(seen, 3L)
})

test_that("inputs read outside observers are their value", {
  skip_if_not_installed("shiny")
  kernel <- local_live_kernel()
  widget <- as_widget(fake_htmlwidget())
  withr::defer(widget$close())
  hera::display(widget)
  comm <- open_view(kernel, widget$id)

  expect_null(widget$inputs$zoom)
  send_input(kernel, comm, widget, "zoom", 4L)
  send_input(kernel, comm, widget, "bounds", list(north = 1))
  expect_identical(widget$inputs$zoom, 4L)
  expect_identical(widget$inputs[["zoom"]], 4L)
  expect_identical(names(widget$inputs), c("bounds", "zoom"))
  expect_identical(
    as.list(widget$inputs),
    list(bounds = list(north = 1L), zoom = 4L)
  )
  expect_error(widget$inputs$zoom <- 1L, "read-only")
})

test_that("a reactive widget follows the inputs it reads", {
  skip_if_not_installed("shiny")
  kernel <- local_live_kernel()
  map <- as_widget(fake_htmlwidget())
  withr::defer(map$close())
  hera::display(map)
  comm <- open_view(kernel, map$id)

  runs <- 0L
  table <- reactive_widget({
    runs <<- runs + 1L
    fake_htmlwidget(list(zoom = map$inputs$zoom %||% 0L))
  })
  expect_s3_class(table, "Widget")
  expect_identical(runs, 1L)
  expect_identical(table$htmlwidget$x$zoom, 0L)

  send_input(kernel, comm, map, "zoom", 5L)
  expect_identical(runs, 2L)
  expect_identical(table$htmlwidget$x$zoom, 5L)

  # Closed, it no longer runs.
  table$close()
  send_input(kernel, comm, map, "zoom", 6L)
  expect_identical(runs, 2L)
})

test_that("a reactive widget whose expression fails is an error", {
  skip_if_not_installed("shiny")
  expect_snapshot(reactive_widget(stop("no data")), error = TRUE)
})

test_that("proxies in observers send their calls after the input", {
  skip_if_not_installed("leaflet")
  skip_if_not_installed("shiny")
  kernel <- local_live_kernel()
  map <- as_widget(leaflet::leaflet())
  withr::defer(map$close())
  hera::display(map)
  comm <- open_view(kernel, map$id)
  session <- widget_session(map)

  observer <- shiny::observe({
    zoom <- map$inputs$zoom
    if (!is.null(zoom) && zoom > 10) {
      leaflet::leafletProxy("map", session = session) |>
        leaflet::setView(lng = 2.35, lat = 48.85, zoom = 10)
    }
  })
  withr::defer(observer$destroy())
  flush_run()

  send_input(kernel, comm, map, "zoom", 12L)
  data <- lapply(kernel$sent(comm), function(m) m$data)
  customs <- Filter(function(d) identical(d$method, "custom"), data)
  expect_length(customs, 1L)
  expect_identical(customs[[1]]$message$calls[[1]]$method, "setView")
})

test_that("observers read what the handler for an input's type made", {
  skip_if_not_installed("shiny")
  calls <- 0L
  shiny::registerInputHandler("test.reactive", force = TRUE, function(x, ...) {
    calls <<- calls + 1L
    if (identical(x, "fails")) {
      stop("boom")
    }
    paste("made of", x)
  })
  withr::defer(shiny::removeInputHandler("test.reactive"))
  kernel <- local_live_kernel()
  widget <- as_widget(fake_htmlwidget())
  withr::defer(widget$close())
  hera::display(widget)
  comm <- open_view(kernel, widget$id)

  seen <- list()
  observer <- shiny::observe({
    seen <<- c(seen, list(widget$inputs$x))
  })
  withr::defer(observer$destroy())
  flush_run()

  send_input(kernel, comm, widget, "x:test.reactive", "a")
  expect_identical(seen, list(NULL, "made of a"))
  # The same value again is skipped, before the handler.
  send_input(kernel, comm, widget, "x:test.reactive", "a")
  expect_identical(calls, 1L)
  expect_length(seen, 2L)
  # An input that is ignored, as its handler failed, runs no observer.
  expect_warning(
    send_input(kernel, comm, widget, "x:test.reactive", "fails"),
    "x:test.reactive"
  )
  expect_length(seen, 2L)
})
