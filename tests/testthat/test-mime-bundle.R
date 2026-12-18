# Outside a kernel there are no comms: widgets show as text, and creating a
# view fails with hera's error. Widgets never render statically.

fake_htmlwidget <- function() {
  structure(
    list(x = list(), width = NULL, height = NULL),
    class = c("fake_widget", "htmlwidget")
  )
}

test_that("widgets offer text and the extension's MIME type", {
  types <- c("text/plain", "application/vnd.r-jupyter.htmlwidget+json")
  widget <- Widget$new(fake_htmlwidget())

  expect_identical(hera::mime_types(widget), types)
  expect_identical(hera::mime_types(fake_htmlwidget()), types)
})

test_that("without comms, widgets and htmlwidgets show as text", {
  widget <- Widget$new(fake_htmlwidget())

  for (x in list(widget, fake_htmlwidget())) {
    bundle <- hera::mime_bundle(x)
    expect_identical(
      bundle$data,
      list(
        "text/plain" = "HTML widget requires a Jupyter notebook with the xeus-r kernel."
      )
    )
    expect_length(bundle$metadata, 0L)

    # Even when a page is asked for.
    bundle <- hera::mime_bundle(x, mimetypes = c("text/plain", "text/html"))
    expect_named(bundle$data, "text/plain")
  }

  expect_length(widget$views, 0L)
})

test_that("a bundle without text has no data outside a kernel", {
  bundle <- hera::mime_bundle(
    fake_htmlwidget(),
    mimetypes = "application/vnd.r-jupyter.htmlwidget+json"
  )
  expect_length(bundle$data, 0L)
})

test_that("the text of a live output names the extension", {
  local_mocked_bindings(
    xeusr_has_capability = function(capability) TRUE,
    .package = "hera"
  )
  expect_identical(
    widget_text_bundle("text/plain")$data[["text/plain"]],
    "HTML widget requires the JupyterLab extension jupyterlab-r-htmlwidget."
  )
})

test_that("views need a kernel", {
  widget <- Widget$new(fake_htmlwidget())
  expect_error(widget$new_view(), class = "hera_xeusr_unavailable")
})

test_that("the comm speaks version 1 of the protocol", {
  expect_identical(widget_comm_target, "r-jupyter.htmlwidget")
  expect_identical(widget_protocol_version, 1L)
})
