# Proxies of widget packages, through a widget's session, as in notebooks.

open_live_widget <- function(htmlwidget, kernel) {
  widget <- live_widget(htmlwidget)
  hera::display(widget)
  comm <- open_view(kernel, widget$id)
  list(widget = widget, comm = comm)
}

customs <- function(kernel, comm) {
  data <- lapply(kernel$sent(comm), function(m) m$data)
  Filter(function(d) identical(d$method, "custom"), data)
}

test_that("a session names the widget's element, whatever the id", {
  widget <- live_widget(fake_htmlwidget())
  withr::defer(widget$close())
  session <- widget_session(widget)

  expect_identical(session$ns("map"), widget$element_id)
  expect_identical(session$ns(NULL), widget$element_id)
  expect_identical(session$token, paste0("widget-", widget$id))
  expect_true(is.environment(session$userData))
  expect_snapshot(widget_session(1), error = TRUE)
})

test_that("leafletProxy() calls wait for the flush, then reach all views", {
  skip_if_not_installed("leaflet")
  skip_if_not_installed("shiny")
  kernel <- local_live_kernel()
  live <- open_live_widget(leaflet::leaflet(), kernel)
  withr::defer(live$widget$close())
  other <- open_view(kernel, live$widget$id)

  proxy <- leaflet::leafletProxy("map", session = widget_session(live$widget))
  leaflet::setView(proxy, lng = 2.35, lat = 48.85, zoom = 5)
  expect_length(customs(kernel, live$comm), 0L)

  flush_run()
  for (comm in list(live$comm, other)) {
    sent <- customs(kernel, comm)
    expect_length(sent, 1L)
    expect_identical(sent[[1]]$type, "leaflet-calls")
    message <- sent[[1]]$message
    expect_identical(message$id, live$widget$element_id)
    call <- message$calls[[1]]
    expect_identical(call$method, "setView")
    expect_identical(call$args, list(list(48.85, 2.35), 5L, list()))
  }

  # Flushing again sends nothing more.
  flush_run()
  expect_length(customs(kernel, live$comm), 1L)
})

test_that("calls are sent as Shiny sends them: NULL is null", {
  skip_if_not_installed("leaflet")
  skip_if_not_installed("shiny")
  kernel <- local_live_kernel()
  live <- open_live_widget(leaflet::leaflet(), kernel)
  withr::defer(live$widget$close())

  proxy <- leaflet::leafletProxy(
    "map",
    session = widget_session(live$widget),
    deferUntilFlush = FALSE
  )
  leaflet::addMarkers(proxy, lng = 3.88, lat = 43.61)

  call <- customs(kernel, live$comm)[[1]]$message$calls[[1]]
  expect_identical(call$method, "addMarkers")
  # layerId, among others, is NULL: null in JSON, not {}.
  expect_true(any(vapply(call$args, is.null, logical(1))))
  expect_false(any(vapply(
    call$args,
    function(a) identical(a, structure(list(), names = character())),
    logical(1)
  )))
})

test_that("dependencies of calls are sent as the manifest, and served", {
  skip_if_not_installed("leaflet")
  skip_if_not_installed("shiny")
  kernel <- local_live_kernel()
  live <- open_live_widget(leaflet::leaflet(), kernel)
  withr::defer(live$widget$close())

  proxy <- leaflet::leafletProxy(
    "map",
    session = widget_session(live$widget),
    deferUntilFlush = FALSE
  )
  leaflet::addMarkers(
    proxy,
    lng = 3.88,
    lat = 43.61,
    clusterOptions = leaflet::markerClusterOptions()
  )

  call <- customs(kernel, live$comm)[[1]]$message$calls[[1]]
  names <- vapply(call$dependencies, function(d) d$name, "")
  expect_true("leaflet-markercluster" %in% names)
  cluster <- call$dependencies[[match("leaflet-markercluster", names)]]
  expect_true(dir.exists(cluster$directory))
  expect_match(cluster$scripts[[1]]$hash, "^sha256:")

  kernel$frontend_send(
    live$comm,
    list(
      method = "files",
      request = 1L,
      files = list(list(
        dependency = cluster$name,
        version = cluster$version,
        path = cluster$scripts[[1]]$path
      ))
    )
  )
  answer <- kernel$sent(live$comm)[[length(kernel$sent(live$comm))]]
  expect_null(answer$data$files[[1]]$error)
  expect_length(answer$buffers, 1L)
})

test_that("dataTableProxy() calls reach the table", {
  skip_if_not_installed("DT")
  kernel <- local_live_kernel()
  live <- open_live_widget(DT::datatable(head(iris)), kernel)
  withr::defer(live$widget$close())

  proxy <- DT::dataTableProxy("table", session = widget_session(live$widget))
  DT::selectRows(proxy, c(2, 3))
  flush_run()

  sent <- customs(kernel, live$comm)
  expect_identical(sent[[1]]$type, "datatable-calls")
  expect_identical(
    sent[[1]]$message,
    list(
      id = live$widget$element_id,
      call = list(method = "selectRows", args = list(list(2L, 3L), FALSE))
    )
  )
})

test_that("plotlyProxy() calls reach the plot", {
  skip_if_not_installed("plotly")
  kernel <- local_live_kernel()
  live <- open_live_widget(
    plotly::plot_ly(x = 1:3, y = 1:3, type = "scatter", mode = "markers"),
    kernel
  )
  withr::defer(live$widget$close())

  proxy <- plotly::plotlyProxy("plot", session = widget_session(live$widget))
  plotly::plotlyProxyInvoke(proxy, "relayout", list(title = "Moved"))

  sent <- customs(kernel, live$comm)
  expect_identical(sent[[1]]$type, "plotly-calls")
  expect_identical(sent[[1]]$message$id, live$widget$element_id)
  expect_identical(sent[[1]]$message$method, "relayout")
  expect_identical(sent[[1]]$message$args, list(list(title = "Moved")))
})

test_that("proxies called from input callbacks are flushed after them", {
  skip_if_not_installed("leaflet")
  skip_if_not_installed("shiny")
  kernel <- local_live_kernel()
  live <- open_live_widget(leaflet::leaflet(), kernel)
  withr::defer(live$widget$close())
  session <- widget_session(live$widget)

  live$widget$on("click", function(value) {
    leaflet::setView(
      leaflet::leafletProxy("map", session = session),
      lng = value$lng,
      lat = value$lat,
      zoom = 10
    )
  })
  kernel$frontend_send(
    live$comm,
    list(
      method = "input",
      name = paste0(live$widget$element_id, "_click"),
      value = list(lng = 2.35, lat = 48.85)
    )
  )

  sent <- customs(kernel, live$comm)
  expect_length(sent, 1L)
  expect_identical(sent[[1]]$message$calls[[1]]$method, "setView")
})

test_that("a session ends when its widget is closed", {
  widget <- live_widget(fake_htmlwidget())
  session <- widget_session(widget)

  ended <- 0L
  session$onSessionEnded(function() ended <<- ended + 1L)
  stop_it <- session$onSessionEnded(function() ended <<- ended + 10L)
  stop_it()

  widget$close()
  expect_identical(ended, 1L)
})

test_that("onFlushed() callbacks run once, or at every flush", {
  widget <- live_widget(fake_htmlwidget())
  withr::defer(widget$close())
  session <- widget_session(widget)

  once <- 0L
  every <- 0L
  session$onFlushed(function() once <<- once + 1L)
  stop_every <- session$onFlushed(function() every <<- every + 1L, once = FALSE)
  withr::defer(stop_every())

  flush_run()
  flush_run()
  expect_identical(once, 1L)
  expect_identical(every, 2L)

  stop_every()
  flush_run()
  expect_identical(every, 2L)
  expect_true(flush_task_callback %in% getTaskCallbackNames())
})

test_that("proxies show as a line in notebooks", {
  skip_if_not_installed("leaflet")
  skip_if_not_installed("shiny")
  widget <- live_widget(leaflet::leaflet())
  withr::defer(widget$close())

  proxy <- leaflet::leafletProxy("map", session = widget_session(widget))
  expect_identical(hera::mime_types(proxy), "text/plain")
  expect_identical(
    hera::mime_bundle(proxy)$data[["text/plain"]],
    paste0("<leaflet_proxy of ", widget$element_id, ">")
  )
})

test_that("onFlushed() callbacks stop when the widget is closed", {
  widget <- live_widget(fake_htmlwidget())
  session <- widget_session(widget)

  every <- 0L
  once <- 0L
  session$onFlushed(function() every <<- every + 1L, once = FALSE)
  session$onFlushed(function() once <<- once + 1L)
  flush_run()
  expect_identical(c(every, once), c(1L, 1L))

  widget$close()
  flush_run()
  expect_identical(every, 1L)

  # A closed widget's session registers nothing.
  session$onFlushed(function() every <<- every + 1L, once = FALSE)
  flush_run()
  expect_identical(every, 1L)
  expect_length(the$flush, 0L)
})

test_that("one-shot onFlushed() callbacks don't pile up on the widget", {
  widget <- live_widget(fake_htmlwidget())
  withr::defer(widget$close())
  session <- widget_session(widget)

  for (i in 1:5) {
    session$onFlushed(function() NULL)
  }
  flush_run()
  expect_length(widget$.__enclos_env__$private$on_close_, 0L)
})

test_that("a flush runs each callback once", {
  widget <- live_widget(fake_htmlwidget())
  withr::defer(widget$close())
  session <- widget_session(widget)

  every <- 0L
  added <- 0L
  stop_every <- session$onFlushed(
    function() {
      every <<- every + 1L
      session$onFlushed(function() added <<- added + 1L)
    },
    once = FALSE
  )
  withr::defer(stop_every())

  flush_run()
  expect_identical(every, 1L)
  expect_identical(added, 1L)
})

test_that("proxies keep their target when the widget is replaced", {
  kernel <- local_live_kernel()
  live <- open_live_widget(fake_htmlwidget(), kernel)
  withr::defer(live$widget$close())
  id <- live$widget$element_id
  session <- widget_session(live$widget)

  replacement <- fake_htmlwidget(list(value = 2))
  replacement$elementId <- "another"
  live$widget$update(replacement)
  expect_identical(live$widget$element_id, id)
  expect_identical(session$ns("map"), id)
  expect_identical(live$widget$htmlwidget$elementId, id)
})

test_that("views send custom messages as the widget does", {
  kernel <- local_live_kernel()
  live <- open_live_widget(fake_htmlwidget(), kernel)
  withr::defer(live$widget$close())
  message <- list(data = data.frame(a = 1:2, b = c("x", "y")), none = NULL)

  live$widget$send("fake-calls", message)
  live$widget$views[[1]]$send("fake-calls", message)

  sent <- customs(kernel, live$comm)
  expect_length(sent, 2L)
  expect_identical(sent[[2]], sent[[1]])
  # Columns, as Shiny sends data frames.
  expect_identical(sent[[1]]$message$data$a, list(1L, 2L))
})
