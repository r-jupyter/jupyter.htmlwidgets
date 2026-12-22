sent_data <- function(kernel, comm) {
  lapply(kernel$sent(comm), function(m) m$data)
}

test_that("a page opens a view, and R sends it render", {
  kernel <- local_live_kernel()
  widget <- live_widget(fake_htmlwidget())
  withr::defer(widget$close())
  hera::display(widget)

  comm <- open_view(kernel, widget$id)
  expect_length(widget$views, 1L)

  sent <- kernel$sent(comm)
  expect_length(sent, 1L)
  render <- sent[[1]]$data
  expect_identical(render$method, "render")

  # The element has the widget's id, so that R knows its inputs' names.
  element_id <- paste0("htmlwidget-", gsub("-", "", widget$id))
  expect_match(render$html, sprintf('id="%s"', element_id), fixed = TRUE)

  names <- vapply(render$dependencies, function(d) d$name, "")
  expect_identical(names, c("fake", "fake-binding"))

  fake <- render$dependencies[[1]]
  expect_identical(fake$version, "1.0.0")
  expect_identical(fake$directory, file.path(fake_directory, "lib"))
  expect_true(fake$all_files)
  expect_identical(
    fake$scripts,
    list(list(
      path = "fake.js",
      hash = sha256(file.path(fake_directory, "lib", "fake.js")),
      size = as.integer(file.size(file.path(fake_directory, "lib", "fake.js")))
    ))
  )
  expect_identical(fake$stylesheets[[1]]$path, "fake.css")
  expect_identical(fake$attachments, list())
  expect_false(render$dependencies[[2]]$all_files)
})

test_that("a page asking for an unknown widget is told so", {
  kernel <- local_live_kernel()
  # As in a kernel that has shown widgets.
  comm_target_register()
  comm <- open_view(kernel, "5f0c9b2e-3d1a-4c7e-9a51-0e6f2b7d8c43")

  sent <- kernel$sent(comm)
  expect_identical(sent[[1]]$type, "close")
  expect_identical(sent[[1]]$data, list(reason = "unknown-widget"))
})

test_that("a page that speaks another version is told which R speaks", {
  kernel <- local_live_kernel()
  widget <- live_widget(fake_htmlwidget())
  withr::defer(widget$close())
  hera::display(widget)

  comm <- kernel$frontend_open(
    "r-jupyter.htmlwidget",
    data = list(version = 2L, widget_id = widget$id)
  )
  sent <- kernel$sent(comm)
  expect_identical(sent[[1]]$type, "close")
  expect_identical(
    sent[[1]]$data,
    list(reason = "unsupported-version", versions = list(1L))
  )
  expect_length(widget$views, 0L)
})

test_that("files are sent as buffers, only those of the dependencies", {
  kernel <- local_live_kernel()
  widget <- live_widget(fake_htmlwidget())
  withr::defer(widget$close())
  hera::display(widget)
  comm <- open_view(kernel, widget$id)

  request <- function(dependency, path) {
    list(dependency = dependency, version = "1.0.0", path = path)
  }
  kernel$frontend_send(
    comm,
    list(
      method = "files",
      request = 3L,
      files = list(
        request("fake", "fake.js"),
        # Not declared, but "fake" has all_files.
        request("fake", "images/marker.png"),
        # Not declared, and "fake-binding" doesn't have all_files.
        request("fake-binding", "other-binding.js"),
        request("fake-binding", "fake-binding.js"),
        request("fake", "../secret.txt"),
        request("fake", "missing.js"),
        request("unknown", "fake.js")
      )
    )
  )

  answer <- kernel$sent(comm)[[2]]
  expect_identical(answer$data$method, "files")
  expect_identical(answer$data$request, 3L)

  files <- answer$data$files
  errors <- vapply(files, function(f) f$error %||% "", "")
  expect_identical(
    errors,
    c("", "", "not-found", "", "not-found", "not-found", "not-found")
  )

  expect_length(answer$buffers, 3L)
  lib <- file.path(fake_directory, "lib")
  expect_identical(files[[1]]$buffer, 0L)
  expect_identical(
    answer$buffers[[1]],
    readBin(file.path(lib, "fake.js"), "raw", 100)
  )
  expect_identical(files[[1]]$hash, sha256(file.path(lib, "fake.js")))
  expect_identical(files[[2]]$buffer, 1L)
  expect_identical(answer$buffers[[2]], as.raw(1:8))
  expect_identical(files[[4]]$buffer, 2L)
})

test_that("inputs reach callbacks, without the element id or the type", {
  kernel <- local_live_kernel()
  widget <- live_widget(fake_htmlwidget())
  withr::defer(widget$close())
  hera::display(widget)
  comm <- open_view(kernel, widget$id)
  element_id <- paste0("htmlwidget-", gsub("-", "", widget$id))

  received <- list()
  widget$on("bounds", function(value, view) {
    received[[length(received) + 1L]] <<- list(value = value, view = view)
  })
  clicks <- 0L
  widget$on("cell_clicked", function(value) clicks <<- clicks + 1L)
  events <- 0L
  widget$on("plotly_click-A", function() events <<- events + 1L)

  input <- function(name, value, priority = NULL) {
    kernel$frontend_send(
      comm,
      list(method = "input", name = name, value = value, priority = priority)
    )
  }

  input(paste0(element_id, "_bounds"), list(north = 1))
  expect_length(received, 1L)
  expect_identical(received[[1]]$value, list(north = 1L))
  expect_identical(received[[1]]$view, widget$views[[1]])
  expect_identical(widget$inputs$bounds, list(north = 1L))

  # The same value again is skipped, as in Shiny.
  input(paste0(element_id, "_bounds"), list(north = 1))
  expect_length(received, 1L)
  input(paste0(element_id, "_bounds"), list(north = 2))
  expect_length(received, 2L)

  # With its type, as DT's.
  input(paste0(element_id, "_cell_clicked:DT.cellInfo"), list(list(row = 1)))
  expect_identical(clicks, 1L)

  # Without the element id, as plotly's, and an event every time.
  input("plotly_click-A", "x", priority = "event")
  input("plotly_click-A", "x", priority = "event")
  expect_identical(events, 2L)
})

test_that("input_name() is the input's own name", {
  expect_identical(input_name("map_bounds", "map"), "bounds")
  expect_identical(input_name("t_cell_edit:DT.cellInfo", "t"), "cell_edit")
  expect_identical(input_name("rt__reactable__selected", "rt"), "selected")
  # Without the element id, or with another's.
  expect_identical(input_name("plotly_click-A", "plot"), "plotly_click-A")
  expect_identical(input_name("other_bounds", "map"), "other_bounds")
})

test_that("$on() replaces the input's callback, unless add = TRUE", {
  kernel <- local_live_kernel()
  widget <- live_widget(fake_htmlwidget())
  withr::defer(widget$close())
  hera::display(widget)
  comm <- open_view(kernel, widget$id)
  zoom <- function(value) {
    called <<- character()
    kernel$frontend_send(
      comm,
      list(method = "input", name = "zoom", value = value)
    )
    called
  }
  called <- character()
  log <- function(what) function() called <<- c(called, what)
  widget$on("bounds", log("bounds"))

  # As a cell that runs again.
  for (i in 1:3) {
    widget$on("zoom", log("first"))
  }
  expect_identical(zoom(1), "first")

  widget$on("zoom", log("second"))
  expect_identical(zoom(2), "second")

  widget$on("zoom", log("third"), add = TRUE)
  expect_identical(zoom(3), c("second", "third"))

  widget$on("zoom", NULL)
  expect_identical(zoom(4), character())

  # Other inputs keep theirs.
  kernel$frontend_send(
    comm,
    list(method = "input", name = "bounds", value = 1)
  )
  expect_identical(called, "bounds")
})

test_that("an error in a callback is a warning, and others still run", {
  kernel <- local_live_kernel()
  widget <- live_widget(fake_htmlwidget())
  withr::defer(widget$close())
  hera::display(widget)
  comm <- open_view(kernel, widget$id)

  ran <- FALSE
  widget$on("zoom", function(value) stop("boom"))
  widget$on("zoom", function(value) ran <<- TRUE, add = TRUE)

  expect_warning(
    kernel$frontend_send(
      comm,
      list(method = "input", name = "zoom", value = 3)
    ),
    "zoom"
  )
  expect_true(ran)
})

test_that("custom messages go to all views, and new views replay them", {
  kernel <- local_live_kernel()
  widget <- live_widget(fake_htmlwidget())
  withr::defer(widget$close())
  hera::display(widget)

  first <- open_view(kernel, widget$id)
  widget$send("fake-calls", list(method = "setView", zoom = 5))
  expect_identical(
    sent_data(kernel, first)[[2]],
    list(
      method = "custom",
      type = "fake-calls",
      message = list(method = "setView", zoom = 5L)
    )
  )

  # As a page reloaded: render, then what changed the widget since.
  second <- open_view(kernel, widget$id)
  sent <- sent_data(kernel, second)
  expect_identical(
    vapply(sent, function(d) d$method, ""),
    c("render", "custom")
  )
  expect_length(widget$views, 2L)
})

test_that("a message can be computed for each open view", {
  kernel <- local_live_kernel()
  widget <- live_widget(fake_htmlwidget())
  withr::defer(widget$close())
  hera::display(widget)

  first <- open_view(kernel, widget$id)
  second <- open_view(kernel, widget$id)
  widget$send("fake-calls", function(view) list(comm = view$comm$id))
  expect_identical(sent_data(kernel, first)[[2]]$message, list(comm = first$id))
  expect_identical(
    sent_data(kernel, second)[[2]]$message,
    list(comm = second$id)
  )

  # Views that open later don't get it.
  third <- open_view(kernel, widget$id)
  expect_identical(
    vapply(sent_data(kernel, third), function(d) d$method, ""),
    "render"
  )
})

test_that("broadcast() calls a function or a method for each view", {
  kernel <- local_live_kernel()
  widget <- live_widget(fake_htmlwidget())
  withr::defer(widget$close())
  hera::display(widget)
  first <- open_view(kernel, widget$id)

  seen <- character()
  widget$broadcast(
    function(view, suffix) {
      seen <<- c(seen, paste0(view$comm$id, suffix))
    },
    suffix = "!"
  )
  expect_identical(seen, paste0(first$id, "!"))

  widget$broadcast("send", "fake-calls", list(zoom = 3))
  expect_identical(sent_data(kernel, first)[[2]]$message, list(zoom = 3L))

  # Views that open later get neither.
  second <- open_view(kernel, widget$id)
  expect_identical(seen, paste0(first$id, "!"))
  expect_identical(
    vapply(sent_data(kernel, second), function(d) d$method, ""),
    "render"
  )
})

test_that("view_call() splices its arguments", {
  got <- NULL
  call <- view_call(function(view, ...) got <<- list(...), !!!list(1, b = 2))
  call(NULL)
  expect_identical(got, list(1, b = 2))
})

test_that("broadcast() warns for a view that fails, and goes on", {
  kernel <- local_live_kernel()
  widget <- live_widget(fake_htmlwidget())
  withr::defer(widget$close())
  hera::display(widget)
  first <- open_view(kernel, widget$id)
  second <- open_view(kernel, widget$id)

  seen <- character()
  expect_warning(
    widget$broadcast(function(view) {
      if (view$comm$id == first$id) {
        stop("no")
      }
      seen <<- c(seen, view$comm$id)
    }),
    "Broadcasting to a view failed"
  )
  expect_identical(seen, second$id)

  expect_error(widget$broadcast("nope"), "has no method")
  expect_error(widget$broadcast(1), "must be a function")
})

test_that("$update() renders all views again, and forgets the log", {
  kernel <- local_live_kernel()
  widget <- live_widget(fake_htmlwidget(list(value = 1)))
  withr::defer(widget$close())
  hera::display(widget)
  comm <- open_view(kernel, widget$id)
  widget$send("fake-calls", list(zoom = 5))

  widget$update(fake_htmlwidget(list(value = 2)))

  sent <- sent_data(kernel, comm)
  expect_identical(
    vapply(sent, function(d) d$method, ""),
    c("render", "custom", "render")
  )
  expect_match(sent[[3]]$html, '{"value":2}', fixed = TRUE)
  # The element id stays the widget's.
  expect_identical(sent[[3]]$html == sent[[1]]$html, FALSE)
  expect_match(sent[[3]]$html, gsub("-", "", widget$id), fixed = TRUE)

  later <- open_view(kernel, widget$id)
  expect_identical(
    vapply(sent_data(kernel, later), function(d) d$method, ""),
    "render"
  )
})

test_that("closing a page's comm forgets its view", {
  kernel <- local_live_kernel()
  widget <- live_widget(fake_htmlwidget())
  withr::defer(widget$close())
  hera::display(widget)

  comm <- open_view(kernel, widget$id)
  view <- widget$views[[1]]
  kernel$frontend_close(comm)

  expect_length(widget$views, 0L)
  expect_true(view$is_closed())
  expect_error(
    view$send("x", list()),
    class = "jupyter_htmlwidgets_closed_view"
  )
})

test_that("closing a widget closes its views, and forgets it", {
  kernel <- local_live_kernel()
  widget <- live_widget(fake_htmlwidget())
  hera::display(widget)
  comm <- open_view(kernel, widget$id)

  widget$close()
  expect_identical(kernel$sent(comm)[[2]]$type, "close")
  expect_null(the$widgets[[widget$id]])

  # A page that opens it later is told it is gone.
  later <- open_view(kernel, widget$id)
  expect_identical(
    kernel$sent(later)[[1]]$data,
    list(reason = "unknown-widget")
  )
})

test_that("live_widget() and friends check their arguments", {
  widget <- live_widget(fake_htmlwidget())
  withr::defer(widget$close())
  expect_identical(live_widget(widget), widget)
  expect_snapshot(error = TRUE, {
    live_widget(1)
    widget$update(1)
  })
})

test_that("subclasses make views of their view_class, and broadcast to them", {
  FakeView <- R6::R6Class(
    "FakeView",
    inherit = WidgetView,
    public = list(
      zoom_to = function(zoom) self$send("fake-calls", list(zoom = zoom))
    )
  )
  FakeWidget <- R6::R6Class(
    "FakeWidget",
    inherit = Widget,
    public = list(
      view_class = FakeView,
      zoom_to = function(zoom) self$broadcast("zoom_to", zoom)
    )
  )

  kernel <- local_live_kernel()
  widget <- FakeWidget$new(fake_htmlwidget())
  withr::defer(widget$close())
  hera::display(widget)
  first <- open_view(kernel, widget$id)
  second <- open_view(kernel, widget$id)
  expect_s3_class(widget$views[[1]], "FakeView")

  widget$zoom_to(7)
  expect_identical(sent_data(kernel, first)[[2]]$message, list(zoom = 7L))
  expect_identical(sent_data(kernel, second)[[2]]$message, list(zoom = 7L))

  expect_error(widget$broadcast("fly_to"), "<FakeView> has no method")
})

test_that("view_class must be a WidgetView", {
  NotAView <- R6::R6Class("NotAView")
  BadWidget <- R6::R6Class(
    "BadWidget",
    inherit = Widget,
    public = list(view_class = NotAView)
  )
  expect_error(BadWidget$new(fake_htmlwidget()), "must be <WidgetView>")
  plain <- Widget$new(fake_htmlwidget())
  withr::defer(plain$close())
  expect_identical(plain$view_class, WidgetView)
})
