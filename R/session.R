#' A Shiny-like session for a widget's proxies
#'
#' @description
#' The proxies of widget packages drive a widget that is shown, from the
#' server of a Shiny app: `leaflet::leafletProxy()`, `DT::dataTableProxy()`,
#' `plotly::plotlyProxy()`. `widget_session()` gives them a session that
#' drives a [Widget] in notebooks instead, so that they work as they are:
#'
#' ```r
#' m <- as_widget(leaflet::leaflet() |> leaflet::addTiles())
#' m
#'
#' leaflet::leafletProxy("map", session = widget_session(m)) |>
#'   leaflet::flyTo(lng = 3.88, lat = 43.61, zoom = 12)
#' ```
#'
#' The session sends custom messages to all the widget's views, and to
#' views that open later. Its `ns()` gives the widget's element id,
#' whatever the proxy's id is.
#'
#' Proxies send their calls when Shiny flushes, unless they are made with
#' `deferUntilFlush = FALSE`. A widget's session flushes after each
#' top-level expression of a cell, and after the callbacks of an input
#' (see [on_input()]): the calls of a loop in a cell are sent when it ends.
#'
#' @param widget A [Widget].
#'
#' @returns A `WidgetSession`.
#'
#' @export
widget_session <- function(widget) {
  check_widget(widget)
  WidgetSession$new(widget)
}

#' @rdname widget_session
#' @format NULL
#' @usage NULL
#' @export
WidgetSession <- R6::R6Class(
  "WidgetSession",
  cloneable = FALSE,

  public = list(
    #' @field userData An environment for the session's data, as in Shiny.
    userData = NULL,

    #' @description Make a session for a widget.
    #' @param widget A [Widget].
    initialize = function(widget) {
      private$widget_ <- widget
      self$userData <- new.env(parent = emptyenv())
    },

    #' @description Send a custom message to the widget's views.
    #' @param type The message's type, such as `"leaflet-calls"`.
    #' @param message The message.
    sendCustomMessage = function(type, message) {
      private$widget_$send(type, message)
      invisible(NULL)
    },

    #' @description The widget's element id, whatever `id` is: proxies
    #'   address the widget through it.
    #' @param id An id, ignored.
    ns = function(id) {
      private$widget_$element_id
    },

    #' @description Call `fun` when the session flushes, until the widget
    #'   is closed.
    #' @param fun A function without arguments.
    #' @param once Whether to call it at the next flush only, or at every
    #'   flush.
    #' @return A function that stops it.
    onFlushed = function(fun, once = TRUE) {
      if (!is.function(fun)) {
        cli::cli_abort("{.arg fun} must be a function.")
      }
      widget <- private$widget_
      if (widget$is_closed()) {
        return(function() invisible(NULL))
      }
      # The widget's closing stops the callback; a callback that runs once
      # no longer needs to be stopped then.
      stop_close <- NULL
      callback <- if (isTRUE(once)) {
        function() {
          stop_close()
          fun()
        }
      } else {
        fun
      }
      stop_flush <- flush_on(callback, once = once)
      stop_close <- widget$on_close(stop_flush)
      function() {
        stop_flush()
        stop_close()
        invisible(NULL)
      }
    },

    #' @description Call `fun` when the widget is closed.
    #' @param fun A function without arguments.
    #' @return A function that stops it.
    onSessionEnded = function(fun) {
      private$widget_$on_close(fun)
    }
  ),

  active = list(
    #' @field token The session's token, read-only.
    token = function(value) {
      if (!missing(value)) {
        cli::cli_abort("{.field token} is read-only.")
      }
      paste0("widget-", private$widget_$id)
    },

    #' @field widget The [Widget], read-only.
    widget = function(value) {
      if (!missing(value)) {
        cli::cli_abort("{.field widget} is read-only.")
      }
      private$widget_
    }
  ),

  private = list(
    widget_ = NULL
  )
)

# Flushing, as Shiny does after an observer: Shiny's pending observers,
# where shiny is loaded, then the callbacks that proxies register with
# onFlushed(). They run after each top-level expression, from a task
# callback, and after an input's callbacks, which run between cells.

flush_task_callback <- "jupyter.htmlwidgets_flush"

flush_on <- function(fun, once = TRUE) {
  if (!is.function(fun)) {
    cli::cli_abort("{.arg fun} must be a function.")
  }
  flush_ensure_task_callback()

  the$flush_count <- (the$flush_count %||% 0L) + 1L
  id <- the$flush_count
  the$flush[[length(the$flush) + 1L]] <- list(
    id = id,
    fun = fun,
    once = isTRUE(once)
  )

  function() {
    the$flush <- Filter(function(callback) callback$id != id, the$flush)
    invisible(NULL)
  }
}

flush_ensure_task_callback <- function() {
  if (!flush_task_callback %in% getTaskCallbackNames()) {
    addTaskCallback(
      function(expr, value, ok, visible) {
        flush_run()
        TRUE
      },
      name = flush_task_callback
    )
  }
}

# Run the flush callbacks, each once. Callbacks that flushing registers, as
# a proxy called from another, run too, a few rounds at most.
flush_run <- function() {
  ran <- integer()
  for (round in 1:10) {
    reactive_flush()
    pending <- Filter(function(callback) !callback$id %in% ran, the$flush)
    if (!length(pending)) {
      break
    }
    ids <- vapply(pending, function(callback) callback$id, 0L)
    ran <- c(ran, ids)
    the$flush <- Filter(
      function(callback) !(callback$once && callback$id %in% ids),
      the$flush
    )

    for (callback in pending) {
      tryCatch(
        callback$fun(),
        error = function(e) {
          cli::cli_warn("A flush callback failed.", parent = e)
        }
      )
    }
  }
  invisible(NULL)
}

# Custom messages as Shiny sends them: its JSON, with jsonlite's settings
# in shiny:::toJSON(), parsed back so that the kernel sends the same JSON.
# HTML dependencies in them become entries of the manifest, as in `render`.
custom_message <- function(message, widget) {
  message <- message_dependencies(message, widget)
  json <- jsonlite::toJSON(
    message,
    dataframe = "columns",
    null = "null",
    na = "null",
    auto_unbox = TRUE,
    digits = getOption("shiny.json.digits", I(16)),
    use_signif = TRUE,
    force = TRUE,
    POSIXt = "ISO8601",
    UTC = TRUE,
    rownames = FALSE,
    keep_vec_names = TRUE,
    json_verbatim = TRUE
  )
  jsonlite::parse_json(json, simplifyVector = FALSE)
}

# Replace the HTML dependencies in a message, wherever they are, with
# entries of the manifest, and let the widget serve their files. Proxies
# such as leaflet's make them Shiny's, served from a resource path
# (shiny::createWebDependency()): their directory is found again there.
message_dependencies <- function(x, widget) {
  if (inherits(x, "html_dependency")) {
    dependency <- dependency_resolve(dependency_unshiny(x))
    widget$add_dependency(dependency)
    return(dependency_manifest(dependency))
  }
  if (is.list(x) && !is.data.frame(x)) {
    x[] <- lapply(x, message_dependencies, widget = widget)
  }
  x
}

dependency_unshiny <- function(dependency) {
  href <- dependency$src$href
  if (
    is.null(dependency$src$file) &&
      !is.null(href) &&
      requireNamespace("shiny", quietly = TRUE)
  ) {
    paths <- shiny::resourcePaths()
    if (href %in% names(paths)) {
      dependency$src <- list(file = paths[[href]])
    }
  }
  dependency
}

# Proxies, as their calls return them: a line, rather than the session they
# hold, which Shiny never shows as calls are made in observers.

proxy_text <- function(x) {
  sprintf("<%s of %s>", class(x)[[1]], x$id %||% "a widget")
}

#' @exportS3Method hera::mime_types
mime_types.leaflet_proxy <- function(x) "text/plain"

#' @exportS3Method hera::mime_bundle
mime_bundle.leaflet_proxy <- function(x, mimetypes = mime_types(x), ...) {
  list(data = list("text/plain" = proxy_text(x)), metadata = list())
}

#' @exportS3Method hera::mime_types
mime_types.dataTableProxy <- function(x) "text/plain"

#' @exportS3Method hera::mime_bundle
mime_bundle.dataTableProxy <- function(x, mimetypes = mime_types(x), ...) {
  list(data = list("text/plain" = proxy_text(x)), metadata = list())
}

#' @exportS3Method hera::mime_types
mime_types.plotly_proxy <- function(x) "text/plain"

#' @exportS3Method hera::mime_bundle
mime_bundle.plotly_proxy <- function(x, mimetypes = mime_types(x), ...) {
  list(data = list("text/plain" = proxy_text(x)), metadata = list())
}
