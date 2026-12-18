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
#' Values cross in one of two ways, the `transport`:
#'
#' * `"page"`: through the page that shows the app, as JSON. A data frame
#'   arrives as Shiny sends it, by columns. Nothing crosses while no page
#'   shows the app. Each of the app's sessions has its own values.
#' * `"socket"`: over a socket between the kernel and the app's process, as
#'   R values. Values cross with no page open, and the app's sessions share
#'   them. The kernel receives the app's values while it is idle where it
#'   runs R's event handlers then, and otherwise after each cell.
#'
#' @param app A Shiny app: an object from [shiny::shinyApp()], or the
#'   directory of an `app.R`.
#' @param port The port the app listens on, on `127.0.0.1`. By default, a
#'   free one.
#' @param height The height of the app in the notebook, in pixels.
#' @param timeout How long to wait for the app to start, in seconds.
#' @param transport How values cross: `"page"` or `"socket"`.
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
run_app <- function(
  app,
  port = NULL,
  height = 400,
  timeout = 30,
  transport = c("page", "socket")
) {
  transport <- rlang::arg_match(transport)
  packages <- c("callr", "shiny", "htmlwidgets")
  if (transport == "socket") {
    packages <- c(packages, "later", "nanonext")
  }
  rlang::check_installed(packages, "to run apps.")
  if (is.character(app)) {
    app <- normalizePath(app, mustWork = TRUE)
  }
  port <- port %||% httpuv::randomPort()
  channel <- if (transport == "socket") channel_listen()

  process <- callr::r_bg(
    function(app, port, channel_url, token) {
      if (!is.null(channel_url)) {
        utils::getFromNamespace("channel_connect", "jupyter.htmlwidgets")(
          channel_url,
          token
        )
      }
      shiny::runApp(
        app,
        port = port,
        host = "127.0.0.1",
        launch.browser = FALSE
      )
    },
    args = list(
      app = app,
      port = port,
      channel_url = channel$url,
      token = channel$token
    ),
    supervise = TRUE
  )
  connection <- if (!is.null(channel)) {
    tryCatch(channel_accept(channel, timeout), error = function(e) {
      process$kill()
      cli::cli_abort(
        c("The app failed to start.", i = "{process$read_all_error()}"),
        parent = e
      )
    })
  }
  url <- sprintf("http://127.0.0.1:%d/", port)
  app_wait(process, port, timeout)

  AppWidget$new(
    app_htmlwidget(url, height),
    process = process,
    connection = connection
  )
}

#' @rdname run_app
#' @export
notebook_value <- function(
  name,
  default = NULL,
  session = shiny::getDefaultReactiveDomain()
) {
  if (!is.null(the$channel)) {
    values <- the$notebook_values
    return(shiny::reactive(values[[name]] %||% default))
  }
  if (is.null(session)) {
    return(shiny::reactive(default))
  }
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
      observer <- shiny::observe({
        message <- list(name = name, value = value())
        if (!is.null(the$channel)) {
          channel_write(the$channel, c(list(kind = "expose"), message))
        } else if (!is.null(session)) {
          session$sendCustomMessage("jupyter-notebook-expose", message)
        }
      })
      # Shiny collects an observer that nothing references, when what it
      # reads is a reactive expression that nothing else references either,
      # as `reactive(nrow(data()))` given here: the observer is kept until
      # its session ends, or for good outside sessions.
      notebook_keep(observer, session)
    })
  }
  invisible(NULL)
}

notebook_keep <- function(observer, session) {
  the$exposed_count <- (the$exposed_count %||% 0L) + 1L
  key <- as.character(the$exposed_count)
  the$exposed[[key]] <- observer
  if (!is.null(session)) {
    session$onSessionEnded(function() {
      observer$destroy()
      the$exposed[[key]] <- NULL
    })
  }
  invisible()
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
    #' @param connection The socket to the app's process, for the
    #'   `"socket"` transport, or `NULL`.
    initialize = function(htmlwidget, process, connection = NULL) {
      super$initialize(htmlwidget)
      private$process_ <- process
      private$connection_ <- connection
      if (!is.null(connection)) {
        receive <- function(message) {
          if (identical(message$kind, "expose") && !self$is_closed()) {
            self$handle_input(message$name, message$value, view = NULL)
          }
        }
        # While the kernel is idle, where it runs R's event handlers, and
        # after each cell, where it doesn't.
        stop_poll <- channel_poll(connection, receive)
        stop_flush <- flush_on(
          function() {
            messages <- tryCatch(
              channel_read_all(connection),
              error = function(e) list()
            )
            for (message in messages) {
              receive(message)
            }
          },
          once = FALSE
        )
        self$on_close(function() {
          stop_poll()
          stop_flush()
          close(connection)
        })
      }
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
        if (!is.null(private$connection_)) {
          channel_write(
            private$connection_,
            list(kind = "value", name = name, value = values[[name]])
          )
          next
        }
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
    process_ = NULL,
    connection_ = NULL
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
