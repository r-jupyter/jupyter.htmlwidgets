#' Shiny apps in notebooks, in their own process
#'
#' @description
#' `run_app()` runs a Shiny app in a background R process, and gives an
#' [AppWidget] that shows it: printing it shows the app in the notebook.
#' The app runs as Shiny always runs, with its own server, and keeps
#' responding while cells run.
#'
#' The app and the notebook share nothing, but they can talk. In the app's
#' server, `notebook_value()` is a reactive value that cells set with
#' `app$set()`, and `notebook_expose()` names reactive values that cells
#' read, reactively, as the app's inputs: `app$inputs$selected`. The app's
#' UI includes `notebook_bridge()`. Outside a notebook, the app runs as
#' usual: `notebook_value()` gives its default, and the exposed values go
#' nowhere.
#'
#' Values cross through the page that shows the app, as JSON: a data frame
#' arrives as Shiny sends it, by columns. The app sees the values set since
#' it was shown, also after the page is reloaded.
#'
#' @param app A Shiny app: an object from [shiny::shinyApp()], or the
#'   directory of an `app.R`.
#' @param port The port the app listens on, on `127.0.0.1`. By default, a
#'   free one.
#' @param height The height of the app in the notebook, in pixels.
#' @param timeout How long to wait for the app to start, in seconds.
#' @param name,default The name of a value, and its value until a cell sets
#'   it.
#' @param ... Reactive expressions, named: the values cells read.
#' @param session The Shiny session.
#'
#' @returns
#' * `run_app()`: an [AppWidget].
#' * `notebook_value()`: a reactive expression.
#' * `notebook_expose()`: `NULL`, invisibly.
#' * `notebook_bridge()`: an HTML dependency, for the app's UI.
#'
#' @examples
#' \dontrun{
#' # app.R
#' ui <- fluidPage(
#'   notebook_bridge(),
#'   sliderInput("n", "n", 1, 100, 10),
#'   textOutput("square")
#' )
#' server <- function(input, output, session) {
#'   n <- notebook_value("n")
#'   observe(updateSliderInput(session, "n", value = req(n())))
#'   output$square <- renderText(input$n^2)
#'   notebook_expose(n = reactive(input$n))
#' }
#' shinyApp(ui, server)
#'
#' # In the notebook
#' app <- run_app("app/")
#' app
#' app$inputs$n
#' app$set(n = 42)
#' }
#'
#' @export
run_app <- function(app, port = NULL, height = 400, timeout = 30) {
  rlang::check_installed(c("callr", "shiny", "htmlwidgets"), "to run apps.")
  if (is.character(app)) {
    app <- normalizePath(app, mustWork = TRUE)
  }
  port <- port %||% httpuv::randomPort()

  process <- callr::r_bg(
    function(app, port) {
      shiny::runApp(
        app,
        port = port,
        host = "127.0.0.1",
        launch.browser = FALSE
      )
    },
    args = list(app = app, port = port),
    supervise = TRUE
  )
  url <- sprintf("http://127.0.0.1:%d/", port)
  app_wait(process, port, timeout)

  AppWidget$new(app_htmlwidget(url, height), process = process)
}

#' @rdname run_app
#' @export
notebook_value <- function(
  name,
  default = NULL,
  session = shiny::getDefaultReactiveDomain()
) {
  input <- notebook_input(name)
  shiny::reactive(session$input[[input]] %||% default)
}

#' @rdname run_app
#' @export
notebook_expose <- function(..., session = shiny::getDefaultReactiveDomain()) {
  values <- list(...)
  if (!rlang::is_named(values)) {
    cli::cli_abort("The values to expose must be named.")
  }
  for (name in names(values)) {
    local({
      name <- name
      value <- values[[name]]
      shiny::observe({
        session$sendCustomMessage(
          "jupyter-notebook-expose",
          list(name = name, value = value())
        )
      })
    })
  }
  invisible(NULL)
}

#' @rdname run_app
#' @export
notebook_bridge <- function() {
  htmltools::htmlDependency(
    "jupyter-notebook-bridge",
    as.character(utils::packageVersion("jupyter.htmlwidgets")),
    src = system.file("bridge", package = "jupyter.htmlwidgets"),
    script = "notebook-bridge.js"
  )
}

# The app's input for a value that cells set.
notebook_input <- function(name) {
  paste0("jupyter_notebook_", name)
}

#' An app's widget
#'
#' @description
#' The [Widget] that [run_app()] gives: it shows the app, and stops its
#' process when it is closed. Its inputs are the values that the app
#' exposes with [notebook_expose()].
#'
#' @export
AppWidget <- R6::R6Class(
  "AppWidget",
  inherit = Widget,

  public = list(
    #' @description Make the widget of an app that runs.
    #' @param htmlwidget The htmlwidget that shows the app.
    #' @param process The app's process, from [callr::r_bg()].
    initialize = function(htmlwidget, process) {
      super$initialize(htmlwidget)
      private$process_ <- process
      self$on_close(function() {
        if (process$is_alive()) process$kill()
      })
    },

    #' @description Set values in the app, that its [notebook_value()]s
    #'   give. Views that open later receive them too.
    #' @param ... The values, named.
    set = function(...) {
      values <- list(...)
      if (!rlang::is_named(values)) {
        cli::cli_abort("The values must be named.")
      }
      for (name in names(values)) {
        self$send(
          "jupyter-notebook-value",
          list(
            id = self$element_id,
            name = name,
            value = values[[name]]
          )
        )
      }
      invisible(self)
    }
  ),

  active = list(
    #' @field process The app's process, read-only.
    process = function(value) {
      if (!missing(value)) {
        cli::cli_abort("{.field process} is read-only.")
      }
      private$process_
    }
  ),

  private = list(
    process_ = NULL
  )
)

app_htmlwidget <- function(url, height) {
  htmlwidgets::createWidget(
    "shinyapp",
    x = list(url = url),
    width = "100%",
    height = height,
    package = "jupyter.htmlwidgets",
    sizingPolicy = htmlwidgets::sizingPolicy(
      defaultWidth = "100%",
      defaultHeight = height,
      padding = 0
    )
  )
}

# Wait for the app to listen, or for its process to fail.
app_wait <- function(process, port, timeout) {
  deadline <- Sys.time() + timeout
  while (Sys.time() < deadline) {
    if (!process$is_alive()) {
      cli::cli_abort(c(
        "The app failed to start.",
        i = "{process$read_all_error()}"
      ))
    }
    listening <- tryCatch(
      {
        connection <- suppressWarnings(
          socketConnection("127.0.0.1", port, open = "r+", timeout = 1)
        )
        close(connection)
        TRUE
      },
      error = function(e) FALSE
    )
    if (listening) {
      return(invisible(TRUE))
    }
    Sys.sleep(0.1)
  }
  process$kill()
  cli::cli_abort("The app didn't start in {timeout} second{?s}.")
}
