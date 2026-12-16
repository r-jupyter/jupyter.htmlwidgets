# A fake htmlwidget, with what a widget package's htmlwidget gives
# htmltools: its element, its data, and two dependencies in the R library.
# "fake" has all_files, and an image that only its stylesheet refers to;
# "fake-binding" doesn't, and shares nothing else of its directory.

fake_directory <- local({
  directory <- tempfile("fake-widget-")
  dir.create(file.path(directory, "lib", "images"), recursive = TRUE)
  dir.create(file.path(directory, "bindings"))
  writeLines("window.fake = true;", file.path(directory, "lib", "fake.js"))
  writeLines(
    ".fake { background: url(images/marker.png); }",
    file.path(directory, "lib", "fake.css")
  )
  writeBin(as.raw(1:8), file.path(directory, "lib", "images", "marker.png"))
  writeLines("// binding", file.path(directory, "bindings", "fake-binding.js"))
  writeLines("// other", file.path(directory, "bindings", "other-binding.js"))
  writeLines("secret", file.path(directory, "secret.txt"))
  normalizePath(directory, winslash = "/")
})

fake_htmlwidget <- function(x = list(value = 1)) {
  structure(
    list(x = x, width = NULL, height = NULL, elementId = NULL),
    class = c("fake_widget", "htmlwidget")
  )
}

registerS3method(
  "as.tags",
  "fake_widget",
  function(x, ...) {
    htmltools::tagList(
      htmltools::tags$div(
        id = x$elementId %||% "fake-widget",
        class = "fake_widget html-widget"
      ),
      htmltools::tags$script(
        type = "application/json",
        `data-for` = x$elementId %||% "fake-widget",
        jsonlite::toJSON(x$x, auto_unbox = TRUE)
      ),
      htmltools::htmlDependency(
        "fake",
        "1.0.0",
        src = file.path(fake_directory, "lib"),
        script = "fake.js",
        stylesheet = "fake.css"
      ),
      htmltools::htmlDependency(
        "fake-binding",
        "1.0.0",
        src = file.path(fake_directory, "bindings"),
        script = "fake-binding.js",
        all_files = FALSE
      )
    )
  },
  envir = asNamespace("htmltools")
)

`%||%` <- function(x, y) if (is.null(x)) y else x

# A kernel whose frontend renders live widgets.
local_live_kernel <- function(.local_envir = parent.frame()) {
  kernel <- hera::local_mock_kernel(.local_envir = .local_envir)
  kernel$frontend_announce(list(
    "r-jupyter.htmlwidget" = list(protocols = list(1L))
  ))
  kernel
}

# Show a widget, and open a view of it as a page does.
open_view <- function(kernel, widget_id) {
  kernel$frontend_open(
    "r-jupyter.htmlwidget",
    data = list(version = 1L, widget_id = widget_id)
  )
}

sha256 <- function(path) {
  paste0("sha256:", digest::digest(file = path, algo = "sha256"))
}
