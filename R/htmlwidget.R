#' @importFrom hera mime_bundle mime_types
#' @importFrom R6 R6Class
#' @importFrom glue glue
#' @importFrom rlang exec
NULL

# The comm to the JupyterLab extension jupyterlab-r-htmlwidget, and the
# version of the protocol this package speaks over it (PROTOCOL.md in the
# extension's repository). The extension closes comms of versions it does
# not know, and the widget then shows as text.
widget_comm_target <- "r-jupyter.htmlwidget"
widget_protocol_version <- 1L

# The MIME type the JupyterLab extension renders, and the text shown where it
# cannot be.
widget_mime_type <- "application/vnd.r-jupyter.htmlwidget+json"
widget_text <- paste(
  "HTML widget requires support for",
  widget_mime_type
)

#' html widget view
#'
#' @export
WidgetView <- R6::R6Class(
  "WidgetView",
  public = list(
    #' @description create a new view for the widget
    #'
    #' @param widget a Widget instance
    initialize = function(widget) {
      private$widget_ <- widget
      private$comm_ <- hera::comm_new(widget_comm_target)
      private$comm_id_ <- private$comm_$id
      private$comm_$on_message(function(message) {
        private$handle_message(message$content$data)
      })
      private$comm_$on_close(function(...) {
        private$cleanup()
      })
      private$closed_ <- FALSE
      private$comm_$open(data = list(version = widget_protocol_version))
    },

    #' @description Explicitely close the view
    close = function() {
      if (private$closed_) {
        return(invisible(self))
      }

      on.exit(private$cleanup(), add = TRUE)
      private$comm_$close()

      invisible(self)
    },

    #' @description send a custom message to the front-end display
    #'
    #' @param type message type
    #' @param message message content
    send = function(type, message) {
      if (isTRUE(private$closed_)) {
        stop("Cannot send a message to a closed <WidgetView>")
      }

      private$comm_$send(list(
        method = "custom",
        type = type,
        message = message
      ))

      invisible(self)
    },

    #' @description short description for this view
    description = function() {
      glue::glue("<View comm_id={self$comm$id} id={self$id}>")
    },

    #' @description is this view closed ?
    is_closed = function() {
      isTRUE(private$closed_)
    }
  ),

  active = list(
    #' @field id read-only dom id for this widget view
    id = function(value) {
      if (!missing(value)) {
        stop("<WidgetView>$id is ready only")
      }
      private$id_
    },

    #' @field widget read-only Widget instance
    widget = function(value) {
      if (!missing(value)) {
        stop("<WidgetView>$widget is ready only")
      }
      private$widget_
    },

    #' @field comm read-only comm for this view
    comm = function(value) {
      if (!missing(value)) {
        stop("<WidgetView>$comm is ready only")
      }
      private$comm_
    }
  ),

  private = list(
    comm_ = NULL,
    comm_id_ = character(),
    id_ = NULL,
    widget_ = NULL,

    closed_ = logical(),

    send_init = function() {
      rendered <- htmltools::renderTags(
        htmltools::as.tags(private$widget_$htmlwidget)
      )
      private$comm_$send(
        data = list(
          method = "init",
          payload = rendered$html
        )
      )
    },

    send_runtime = function() {
      path <- system.file("www", "htmlwidgets.js", package = "htmlwidgets")

      content <- readBin(
        path,
        what = "raw",
        n = file.info(path)$size
      )

      private$comm_$send(
        data = list(
          method = "runtime",
          content = jsonlite::base64_enc(content)
        )
      )
    },

    send_dependencies = function() {
      widget <- private$widget_$htmlwidget

      deps <- htmltools::resolveDependencies(
        htmltools::findDependencies(
          htmltools::as.tags(widget)
        )
      )

      # Runtime is already handled separately
      deps <- Filter(
        function(dep) dep$name != "htmlwidgets",
        deps
      )

      deps_registered <- register_dependencies(deps)

      dependencies <- lapply(deps_registered, function(dep) {
        list(
          name = dep$name,
          version = dep$version,
          scripts = as.list(resource_urls(dep$prefix, dep$scripts)),
          stylesheets = as.list(resource_urls(dep$prefix, dep$stylesheets))
        )
      })

      private$comm_$send(
        data = list(
          method = "dependencies",
          dependencies = dependencies
        )
      )
    },

    handle_message = function(data) {
      if (isTRUE(private$closed_)) {
        return(invisible(NULL))
      }

      switch(
        data$method,
        initialized = {
          private$id_ <- data$id
        },
        input = {
          private$widget_$handle_input(
            data$name,
            data$value,
            self
          )
        },
        init = private$send_init(),
        runtime = private$send_runtime(),
        dependencies = private$send_dependencies()
      )
    },

    cleanup = function() {
      if (private$closed_ && is.null(private$widget_)) {
        return(invisible(NULL))
      }

      private$closed_ <- TRUE

      if (!is.null(private$widget_)) {
        private$widget_$remove_view(private$comm_id_)
      }
      private$widget_ <- NULL

      invisible(NULL)
    }
  )
)

#' Wrapper for html widget
#'
#' Wrapper for html widget, typically made from [htmlwidgets::createWidget()]
#'
#' @export
Widget <- R6::R6Class(
  "Widget",

  active = list(
    #' @field views list of known views for this widget
    views = function(value) {
      if (!missing(value)) {
        stop("<Widget>$views is read-only")
      }
      as.list(private$views_)
    },

    #' @field htmlwidget underlying html widget created from [htmlwidgets::createWidget()]
    htmlwidget = function(value) {
      if (!missing(value)) {
        stop("<Widget>$htmlwidget is read-only")
      }
      private$htmlwidget_
    }
  ),

  public = list(
    #' @field view_class View class, used to create new view for this widget
    view_class = WidgetView,

    #' @description create a new Widget wrapper
    #'
    #' @param htmlwidget see [htmlwidgets::createWidget()]
    initialize = function(htmlwidget) {
      private$htmlwidget_ <- htmlwidget
      private$views_ <- new.env(parent = emptyenv())
      private$input_callbacks_ <- new.env(parent = emptyenv())
    },

    #' @description create a new view for the Widget
    new_view = function() {
      view <- self$view_class$new(self)
      private$views_[[view$comm$id]] <- view
      view
    },

    #' @description remove view
    #'
    #' @param id comm_id of the view to remove
    remove_view = function(id) {
      if (exists(id, envir = private$views_, inherits = FALSE)) {
        rm(list = id, envir = private$views_)
      }

      invisible(self)
    },

    #' @description give a short description for the widget and its views
    description = function() {
      views <- as.list(private$views_)
      out <- glue::glue("<Widget with {length(views)} views>")
      for (i in seq_along(views)) {
        out <- c(out, glue::glue("  {views[[i]]$description()}"))
      }

      out
    },

    #' @description register a callback
    #'
    #' @param name of the input
    #' @param callback callback function. May have arguments value and/or view.
    #' @param add if TRUE the callback is added to the list of existing callbacks, otherwise a new callback list is created
    #' @param after if TRUE the callback is added at the end of the callback list, otherwise on the front
    #'
    on = function(name, callback = NULL, add = TRUE, after = TRUE) {
      if (is.null(callback)) {
        private$input_callbacks_[[name]] <- NULL
      } else if (is.function(callback)) {
        # TODO: check that the function is what is expected

        if (isTRUE(add)) {
          if (isTRUE(after)) {
            private$input_callbacks_[[name]] <- append(
              private$input_callbacks_[[name]],
              list(callback)
            )
          } else {
            private$input_callbacks_[[name]] <- append(
              callback,
              private$input_callbacks_[[name]]
            )
          }
        } else {
          private$input_callbacks_[[name]] <- list(callback)
        }
      }

      invisible(self)
    },

    #' @description handle input from front end
    #'
    #' @param name name of the input
    #' @param value value of the input
    #' @param view WidgetView the input originated from
    #'
    #' @details if a callback is registered for this input, it's called
    handle_input = function(name, value, view) {
      prefix <- paste0(view$id, "_")

      if (!startsWith(name, prefix)) {
        return(invisible(NULL))
      }

      input_name <- substring(name, nchar(prefix) + 1L)
      callbacks <- private$input_callbacks_[[input_name]]

      for (callback in callbacks) {
        formals <- names(formals(callback))

        # TODO: do something with the error
        withCallingHandlers(error = function(e) {}, {
          args <- list()
          if ("value" %in% formals) {
            args <- append(args, list(value = value))
          }
          if ("view" %in% formals) {
            args <- append(args, list(view = view))
          }

          rlang::exec(callback, !!!args)
        })
      }

      invisible(self)
    },

    #' @description close the widget and its views
    close = function() {
      ids <- ls(private$views_)

      for (id in ids) {
        private$views_[[id]]$close()
      }
      private$views_ <- new.env(parent = emptyenv())
      private$input_callbacks_ <- new.env(parent = emptyenv())

      invisible(self)
    },

    #' @description broadcast a method call to all views
    #'
    #' @param method name of the method
    #' @param ... additional parameters for the method
    #'
    #' @details if method is a function, it is called with
    #' view as the first parameter, followed by ...
    #'
    #' if method is a string, the corresponding method is called, without
    #' passing view
    broadcast = function(method, ...) {
      for (view in as.list(private$views_)) {
        if (view$is_closed() || is.null(view$id)) {
          next
        }

        if (is.function(method)) {
          method(view, ...)
        } else {
          view[[method]](...)
        }
      }

      invisible(self)
    },

    #' @description send a message to all views
    #'
    #' @param type message type
    #' @param message Either a list, sent directly to all views, or a function
    #'   that is called with view as its parameter. This allows view specific
    #'   tuning of the message.
    send = function(type, message) {
      fun <- if (is.function(message)) {
        function(view) {
          view$send(type, message(view))
        }
      } else {
        function(view) {
          view$send(type, message)
        }
      }
      self$broadcast(fun)
    }
  ),

  private = list(
    views_ = NULL,
    input_callbacks_ = NULL,
    htmlwidget_ = NULL
  )
)

# A widget is shown in a view, over a comm: without comms, as outside a
# kernel, it shows as a standalone page.
can_show_widget <- function(mimetypes) {
  widget_mime_type %in% mimetypes && hera::xeusr_has_capability("comm")
}

widget_text_bundle <- function(mimetypes) {
  data <- list()
  if ("text/plain" %in% mimetypes) {
    data[["text/plain"]] <- widget_text
  }
  list(data = data, metadata = list())
}

# Where a widget can't be shown live, it shows as a standalone page with its
# dependencies inlined, isolated in the notebook: the page hera makes for
# htmltools tags. It needs no kernel and no extension, and it stays in the
# notebook, but it does not send inputs to R. Live outputs don't carry it:
# for widgets such as plotly it is several megabytes.
widget_static_bundle <- function(htmlwidget, mimetypes) {
  bundle <- widget_text_bundle(mimetypes)

  if ("text/html" %in% mimetypes) {
    page <- mime_bundle(
      htmltools::as.tags(htmlwidget),
      mimetypes = "text/html"
    )
    bundle$data[["text/html"]] <- page$data[["text/html"]]
    bundle$metadata[["text/html"]] <- page$metadata[["text/html"]]
  }

  bundle
}

#' @export
mime_types.Widget <- function(x) {
  c("text/plain", "text/html", widget_mime_type)
}

#' @export
mime_types.WidgetView <- function(x) {
  c("text/plain", widget_mime_type)
}

#' @export
mime_types.htmlwidget <- function(x) {
  c("text/plain", "text/html", widget_mime_type)
}

#' @export
mime_bundle.Widget <- function(x, mimetypes = mime_types(x), ...) {
  if (!can_show_widget(mimetypes)) {
    return(widget_static_bundle(x$htmlwidget, mimetypes))
  }

  view <- x$new_view()
  mime_bundle(view, mimetypes = mimetypes, ...)
}

#' @export
mime_bundle.WidgetView <- function(x, mimetypes = mime_types(x), ...) {
  if (x$is_closed()) {
    cli::cli_abort(
      "Can't display a closed {.cls WidgetView}.",
      class = "jupyter_htmlwidgets_closed_view"
    )
  }

  bundle <- widget_text_bundle(mimetypes)
  if (widget_mime_type %in% mimetypes) {
    bundle$data[[widget_mime_type]] <- list(
      comm_id = x$comm$id,
      version = widget_protocol_version
    )
  }

  bundle
}

#' @export
mime_bundle.htmlwidget <- function(x, mimetypes = mime_types(x), ...) {
  if (!can_show_widget(mimetypes)) {
    return(widget_static_bundle(x, mimetypes))
  }

  mime_bundle(Widget$new(x), mimetypes = mimetypes, ...)
}

read_resource <- function(name, version, src, path) {
  file <- file.path(src, path)
  list(
    name = name,
    version = version,
    path = path,
    content = jsonlite::base64_enc(
      readBin(file, "raw", n = file.info(file)$size)
    )
  )
}

register_dependencies <- function(dependencies) {
  dependencies <- htmltools::resolveDependencies(dependencies)

  http_start()

  lapply(dependencies, function(dep) {
    directory <- dep$src$file

    if (is.null(directory)) {
      stop(
        "Dependency '",
        dep$name,
        "' does not have a local resource directory."
      )
    }

    directory <- normalizePath(
      directory,
      winslash = "/",
      mustWork = TRUE
    )

    prefix <- paste0(
      "htmlwidget-",
      gsub("[^A-Za-z0-9._-]", "-", dep$name),
      "-",
      gsub("[^A-Za-z0-9._-]", "-", dep$version)
    )

    http_add_resource_path(prefix, directory)

    list(
      name = dep$name,
      version = dep$version,
      prefix = prefix,
      scripts = dep$script,
      stylesheets = dep$stylesheet
    )
  })
}

resource_urls <- function(prefix, files) {
  vapply(
    files,
    function(file) {
      http_url(paste(prefix, file, sep = "/"))
    },
    character(1),
    USE.NAMES = FALSE
  )
}
