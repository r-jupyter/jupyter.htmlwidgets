# Outside a kernel there are no comms: widgets show as a standalone page,
# and creating a view fails with hera's error.

fake_htmlwidget <- function() {
  structure(
    list(x = list(), width = NULL, height = NULL),
    class = c("fake_widget", "htmlwidget")
  )
}

# What a widget package's htmlwidget gives htmltools: its markup, and its
# dependencies, as files in the R library.
local({
  directory <- tempfile("fake-widget-")
  dir.create(directory)
  writeLines("window.fakeWidget = true;", file.path(directory, "fake.js"))

  registerS3method(
    "as.tags",
    "fake_widget",
    function(x, ...) {
      htmltools::tagList(
        htmltools::tags$div(id = "fake-widget", class = "html-widget"),
        htmltools::htmlDependency(
          "fake",
          "1.0.0",
          src = directory,
          script = "fake.js"
        )
      )
    },
    envir = asNamespace("htmltools")
  )
})

test_that("widgets offer text, a page and the extension's MIME type", {
  types <- c(
    "text/plain",
    "text/html",
    "application/vnd.r-jupyter.htmlwidget+json"
  )
  widget <- Widget$new(fake_htmlwidget())

  expect_identical(hera::mime_types(widget), types)
  expect_identical(hera::mime_types(fake_htmlwidget()), types)
})

test_that("without comms, widgets and htmlwidgets show as a standalone page", {
  widget <- Widget$new(fake_htmlwidget())

  for (x in list(widget, fake_htmlwidget())) {
    bundle <- hera::mime_bundle(x)
    expect_named(bundle$data, c("text/plain", "text/html"))
    expect_match(bundle$data[["text/plain"]], "requires support for")

    page <- bundle$data[["text/html"]]
    expect_match(page, "^<!doctype html>")
    expect_match(
      page,
      '<div id="fake-widget" class="html-widget"></div>',
      fixed = TRUE
    )
    # The dependency is inlined: the notebook can't reach the R library.
    expect_match(
      page,
      '<script src="data:application/javascript;base64,',
      fixed = TRUE
    )

    expect_identical(bundle$metadata, list("text/html" = list(isolated = TRUE)))
  }

  expect_length(widget$views, 0L)
})

test_that("the page is left out when it isn't asked for", {
  bundle <- hera::mime_bundle(
    fake_htmlwidget(),
    mimetypes = c("text/plain", "application/vnd.r-jupyter.htmlwidget+json")
  )
  expect_named(bundle$data, "text/plain")
  expect_length(bundle$metadata, 0L)
})

test_that("a bundle without text or page has no data outside a kernel", {
  bundle <- hera::mime_bundle(
    fake_htmlwidget(),
    mimetypes = "application/vnd.r-jupyter.htmlwidget+json"
  )
  expect_length(bundle$data, 0L)
})

test_that("views need a kernel", {
  widget <- Widget$new(fake_htmlwidget())
  expect_error(widget$new_view(), class = "hera_xeusr_unavailable")
})

test_that("the comm speaks version 1 of the protocol", {
  expect_identical(widget_comm_target, "r-jupyter.htmlwidget")
  expect_identical(widget_protocol_version, 1L)
})
