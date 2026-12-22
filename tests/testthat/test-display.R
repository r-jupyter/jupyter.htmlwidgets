test_that("widgets offer text and the extension's MIME type", {
  types <- c("text/plain", "application/vnd.r-jupyter.htmlwidget+json")
  widget <- Widget$new(fake_htmlwidget())
  withr::defer(widget$close())
  expect_identical(hera::mime_types(widget), types)
  expect_identical(hera::mime_types(fake_htmlwidget()), types)
})

test_that("outside a kernel, widgets show as text", {
  widget <- Widget$new(fake_htmlwidget())
  withr::defer(widget$close())

  for (x in list(widget, fake_htmlwidget())) {
    bundle <- hera::mime_bundle(x)
    expect_identical(
      bundle$data,
      list(
        "text/plain" = "HTML widget requires a Jupyter notebook with the xeus-r kernel."
      )
    )
    expect_length(bundle$metadata, 0L)

    # Widgets never render statically, even when a page is asked for.
    bundle <- hera::mime_bundle(x, mimetypes = c("text/plain", "text/html"))
    expect_named(bundle$data, "text/plain")
  }
})

test_that("without a frontend that renders them, the text names the extension", {
  # As nbconvert, or JupyterLab without the extension: nothing announced.
  kernel <- hera::local_mock_kernel()
  hera::display(fake_htmlwidget())

  output <- kernel$outputs()[[1]]
  expect_identical(
    output$data,
    list(
      "text/plain" = "HTML widget requires the JupyterLab extension jupyterlab-r-htmlwidget."
    )
  )
  expect_length(ls(the$widgets), 0L)
})

test_that("with a frontend that renders them, widgets show live", {
  kernel <- local_live_kernel()
  hera::display(fake_htmlwidget())

  output <- kernel$outputs()[[1]]
  expect_named(
    output$data,
    c("text/plain", "application/vnd.r-jupyter.htmlwidget+json")
  )
  data <- output$data[["application/vnd.r-jupyter.htmlwidget+json"]]
  expect_identical(data$version, 1L)
  expect_match(
    data$widget_id,
    "^[0-9a-f]{8}-[0-9a-f]{4}-4[0-9a-f]{3}-[89ab][0-9a-f]{3}-[0-9a-f]{12}$"
  )

  widget <- the$widgets[[data$widget_id]]
  expect_s3_class(widget, "Widget")
  widget$close()
})

test_that("a frontend that speaks another version gets text", {
  kernel <- hera::local_mock_kernel()
  kernel$frontend_announce(list(
    "r-jupyter.htmlwidget" = list(protocols = list(2L))
  ))
  hera::display(fake_htmlwidget())
  expect_named(kernel$outputs()[[1]]$data, "text/plain")
})

test_that("a widget shown twice is one widget", {
  kernel <- local_live_kernel()
  widget <- live_widget(fake_htmlwidget())
  withr::defer(widget$close())

  hera::display(widget)
  hera::display(widget)

  ids <- vapply(
    kernel$outputs(),
    function(o) o$data[["application/vnd.r-jupyter.htmlwidget+json"]]$widget_id,
    ""
  )
  expect_identical(ids, rep(widget$id, 2))
})

test_that("widget ids don't depend on the random seed", {
  set.seed(1)
  a <- widget_id_new()
  set.seed(1)
  b <- widget_id_new()
  expect_false(identical(a, b))

  set.seed(1)
  before <- runif(1)
  set.seed(1)
  widget_id_new()
  expect_identical(runif(1), before)
})
