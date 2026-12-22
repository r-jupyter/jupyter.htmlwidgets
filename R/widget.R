#' @importFrom hera mime_bundle mime_types
#' @importFrom R6 R6Class
#' @importFrom rlang %||%
NULL

# The comm to the JupyterLab extension jupyterlab-r-htmlwidget, and the
# version of the protocol this package speaks over it (PROTOCOL.md in the
# extension's repository). The extension opens a comm for each view of a
# widget, with the widget's id.
widget_comm_target <- "r-jupyter.htmlwidget"
widget_protocol_version <- 1L

# The package's state: the live widgets, by id, and the hashes of the
# files of their dependencies.
the <- new.env(parent = emptyenv())
the$widgets <- new.env(parent = emptyenv())
the$hashes <- new.env(parent = emptyenv())
the$count <- 0L

# A UUID for a widget, unique across kernels: the id of a widget in a saved
# notebook never names a widget of another kernel. It doesn't use R's random
# numbers, which a notebook may seed.
widget_id_new <- function() {
  the$count <- the$count + 1L
  hex <- digest::digest(
    list(Sys.time(), Sys.getpid(), the$count, tempdir(), proc.time()),
    algo = "md5"
  )
  chars <- strsplit(hex, "")[[1]]
  chars[13] <- "4"
  chars[17] <- c("8", "9", "a", "b")[strtoi(chars[17], 16L) %% 4L + 1L]
  hex <- paste(chars, collapse = "")
  paste(
    substr(hex, 1, 8),
    substr(hex, 9, 12),
    substr(hex, 13, 16),
    substr(hex, 17, 20),
    substr(hex, 21, 32),
    sep = "-"
  )
}

#' Live htmlwidgets
#'
#' @description
#' A `Widget` is an htmlwidget shown live in notebooks. It has an id, which
#' the notebook's output holds, and a view for each page that shows it,
#' each over a comm that the page opens. A page that is reloaded shows it
#' live again, while the kernel runs.
#'
#' A widget receives the inputs that the htmlwidget sets, as in Shiny, from
#' all its views, and sends custom messages to all of them. A view that
#' opens later receives the custom messages sent since the widget's last
#' payload, so that it shows what they changed.
#'
#' Printing an htmlwidget makes a `Widget`; [live_widget()] keeps a handle on
#' it.
#'
#' @section Input types:
#' Widgets may give an input a type, as DT does for `cells_selected`. As in
#' Shiny, the handler registered for the type with
#' `shiny::registerInputHandler()` makes the input's value: a matrix for
#' `cells_selected`. This needs the shiny package. DT's `cell_edit` is a data
#' frame, as in Shiny, without it too. An input whose type has no handler
#' keeps the value that the widget sent.
#'
#' @section Extending:
#' Both classes are meant to be extended. A subclass of `WidgetView` adds
#' methods to drive one view; a subclass of `Widget` names it as its
#' `view_class`, and calls those methods on every view with `$broadcast()`:
#'
#' ```r
#' MapView <- R6::R6Class("MapView",
#'   inherit = WidgetView,
#'   public = list(
#'     fly_to = function(lat, lng, zoom) {
#'       self$send("leaflet-calls", list(
#'         id = self$widget$htmlwidget$elementId,
#'         calls = list(list(method = "flyTo", args = list(c(lat, lng), zoom)))
#'       ))
#'     }
#'   )
#' )
#'
#' MapWidget <- R6::R6Class("MapWidget",
#'   inherit = Widget,
#'   public = list(
#'     view_class = MapView,
#'     fly_to = function(lat, lng, zoom) self$broadcast("fly_to", lat, lng, zoom)
#'   )
#' )
#'
#' m <- MapWidget$new(leaflet::addTiles(leaflet::leaflet()))
#' m
#' m$fly_to(43.61, 3.88, 12)
#' ```
#'
#' Only the views open at the time get the calls: views that open later,
#' as a page that is reloaded, don't.
#'
#' @export
Widget <- R6::R6Class(
  "Widget",

  public = list(
    #' @field view_class The class of the widget's views: [WidgetView], or
    #'   a class that inherits from it.
    view_class = NULL,

    #' @description Make a live widget from an htmlwidget.
    #'
    #' @param htmlwidget An htmlwidget, from [htmlwidgets::createWidget()].
    initialize = function(htmlwidget) {
      if (is.null(self$view_class)) {
        self$view_class <- WidgetView
      }
      if (!r6_inherits(self$view_class, "WidgetView")) {
        cli::cli_abort(
          "{.field view_class} must be {.cls WidgetView} or inherit from it."
        )
      }
      private$id_ <- widget_id_new()
      private$views_ <- new.env(parent = emptyenv())
      private$callbacks_ <- new.env(parent = emptyenv())
      private$inputs_ <- new.env(parent = emptyenv())
      private$sent_ <- new.env(parent = emptyenv())
      private$set_htmlwidget(htmlwidget)
      the$widgets[[private$id_]] <- self
    },

    #' @description Call a function when the htmlwidget sets an input. It
    #'   replaces the input's callback, so that running a cell again doesn't
    #'   call it twice.
    #'
    #' @param name Name of the input, without the widget's element id: for
    #'   leaflet's `<id>_bounds`, `"bounds"`.
    #' @param callback A function, called with the arguments it has among
    #'   `value`, the input's value, and `view`, the [WidgetView] it comes
    #'   from. `NULL` removes the input's callbacks.
    #' @param add If `TRUE`, the callback is added to the input's callbacks,
    #'   instead of replacing them.
    #' @param after With `add = TRUE`, whether the callback is called after
    #'   the others, or before.
    on = function(name, callback = NULL, add = FALSE, after = TRUE) {
      if (is.null(callback)) {
        private$callbacks_[[name]] <- NULL
        return(invisible(self))
      }
      if (!is.function(callback)) {
        cli::cli_abort("{.arg callback} must be a function or {.code NULL}.")
      }

      callbacks <- if (isTRUE(add)) private$callbacks_[[name]]
      private$callbacks_[[name]] <- if (isTRUE(after)) {
        c(callbacks, list(callback))
      } else {
        c(list(callback), callbacks)
      }

      invisible(self)
    },

    #' @description Handle an input from a view: keep its value, and call
    #'   its callbacks. An input with the value it had is skipped, unless
    #'   its priority is `"event"`, as in Shiny. The value of an input with
    #'   a type, after `:` in its name, is made by the handler for the type:
    #'   see the section on input types.
    #'
    #' @param name Name of the input, as the htmlwidget set it.
    #' @param value Its value.
    #' @param view The [WidgetView] it comes from.
    #' @param priority `"event"`, or `NULL`.
    handle_input = function(name, value, view, priority = NULL) {
      full_name <- name
      name <- input_name(name, private$element_id_)
      event <- identical(priority, "event")

      # What the widget sent is compared, not what a handler made of it.
      sent <- list(type = input_type(full_name), value = value)
      if (!event && identical(private$sent_[[name]], sent)) {
        return(invisible(self))
      }
      private$sent_[[name]] <- sent

      converted <- tryCatch(
        list(value = input_convert(full_name, value, self)),
        error = function(e) {
          cli::cli_warn(
            "The input handler for {.val {full_name}} failed: the input is ignored.",
            parent = e
          )
          NULL
        }
      )
      if (is.null(converted)) {
        return(invisible(self))
      }
      value <- converted$value
      private$inputs_[[name]] <- value

      for (callback in private$callbacks_[[name]]) {
        callback_call(callback, value = value, view = view, input = name)
      }
      # As Shiny flushes after observers: what proxies in the callbacks
      # deferred is sent now, not after the next cell.
      flush_run()

      invisible(self)
    },

    #' @description Send a custom message to all the views, to the
    #'   htmlwidget's handler for its type, as `session$sendCustomMessage()`
    #'   does in Shiny. Views that open later receive it too.
    #'
    #' @param type The message's type.
    #' @param message The message, sent as JSON as Shiny sends it, or a
    #'   function of the [WidgetView] that returns it, for a message of each
    #'   view's own. A function reaches the open views only. HTML
    #'   dependencies in it are sent as entries of the manifest.
    send = function(type, message) {
      if (is.function(message)) {
        compute <- message
        return(self$broadcast(function(view) {
          view$send_data(private$custom_data(type, compute(view)))
        }))
      }
      data <- private$custom_data(type, message)
      private$log_ <- c(private$log_, list(data))
      for (view in self$views) {
        view$send_data(data)
      }
      invisible(self)
    },

    #' @description Call a function, or a method, for each open view. Views
    #'   that open later don't get it. An error for one view is a warning:
    #'   the other views still get theirs.
    #'
    #' @param method A function, called with the [WidgetView] and `...`, or
    #'   the name of a method of the widget's `view_class`, called with
    #'   `...`.
    #' @param ... <[`dynamic-dots`][rlang::dyn-dots]> Arguments
    #'   for `method`.
    broadcast = function(method, ...) {
      call <- view_call(method, ..., view_class = self$view_class)
      for (view in self$views) {
        call(view)
      }
      invisible(self)
    },

    #' @description Give the widget a new htmlwidget, which all its views
    #'   render, as Shiny renders an output again. The custom messages sent
    #'   until then are forgotten. The widget keeps its element id, which
    #'   its inputs and proxies use, whatever the htmlwidget's is.
    #'
    #' @param htmlwidget An htmlwidget.
    update = function(htmlwidget) {
      private$set_htmlwidget(htmlwidget)
      private$log_ <- list()
      private$dependencies_ <- list()
      for (view in self$views) {
        view$render()
      }
      invisible(self)
    },

    #' @description Close the widget and its views. Pages then show that it
    #'   is no longer available.
    close = function() {
      for (view in self$views) {
        view$close()
      }
      callbacks <- private$on_close_
      private$on_close_ <- list()
      for (callback in callbacks) {
        tryCatch(
          callback$fun(),
          error = function(e) {
            cli::cli_warn(
              "A callback of the widget's closing failed.",
              parent = e
            )
          }
        )
      }
      if (exists(private$id_, envir = the$widgets, inherits = FALSE)) {
        rm(list = private$id_, envir = the$widgets)
      }
      invisible(self)
    },

    #' @description Whether the widget is closed.
    is_closed = function() {
      !identical(the$widgets[[private$id_]], self)
    },

    #' @description Print a short description of the widget.
    #' @param ... Unused.
    print = function(...) {
      cli::cat_line(
        "<Widget ",
        class(private$htmlwidget_)[[1]],
        " id=",
        private$id_,
        ", ",
        length(self$views),
        " view(s)>"
      )
      invisible(self)
    },

    #' @description Add a view, for a comm that a page opened. Called by
    #'   the comm target.
    #' @param comm The comm.
    add_view = function(comm) {
      view <- self$view_class$new(self, comm)
      private$views_[[comm$id]] <- view
      view$render()
      for (data in private$log_) {
        view$send_data(data)
      }
      invisible(view)
    },

    #' @description Call `fun` when the widget is closed.
    #' @param fun A function without arguments.
    #' @return A function that stops it.
    on_close = function(fun) {
      private$on_close_count_ <- private$on_close_count_ + 1L
      id <- private$on_close_count_
      private$on_close_[[length(private$on_close_) + 1L]] <- list(
        id = id,
        fun = fun
      )
      function() {
        private$on_close_ <- Filter(function(c) c$id != id, private$on_close_)
        invisible(NULL)
      }
    },

    #' @description Serve the files of a dependency that a custom message
    #'   carries, until the widget gets a new htmlwidget.
    #' @param dependency A resolved HTML dependency.
    add_dependency = function(dependency) {
      known <- Find(
        function(d) {
          identical(d$name, dependency$name) &&
            identical(d$version, dependency$version)
        },
        self$dependencies
      )
      if (is.null(known)) {
        private$dependencies_ <- c(private$dependencies_, list(dependency))
      }
      invisible(self)
    },

    #' @description Forget a view, once its comm is closed.
    #' @param id The id of the view's comm.
    remove_view = function(id) {
      if (exists(id, envir = private$views_, inherits = FALSE)) {
        rm(list = id, envir = private$views_)
      }
      invisible(self)
    }
  ),

  active = list(
    #' @field id The widget's id, read-only.
    id = function(value) {
      if (!missing(value)) {
        cli::cli_abort("{.field id} is read-only.")
      }
      private$id_
    },

    #' @field htmlwidget The htmlwidget, read-only: see `$update()`.
    htmlwidget = function(value) {
      if (!missing(value)) {
        cli::cli_abort(
          "{.field htmlwidget} is read-only: use {.code $update()}."
        )
      }
      private$htmlwidget_
    },

    #' @field views The open views, a list, read-only.
    views = function(value) {
      if (!missing(value)) {
        cli::cli_abort("{.field views} is read-only.")
      }
      unname(as.list(private$views_))
    },

    #' @field inputs The last value of each input, from any view, a named
    #'   list, read-only.
    inputs = function(value) {
      if (!missing(value)) {
        cli::cli_abort("{.field inputs} is read-only.")
      }
      as.list(private$inputs_)
    },

    #' @field element_id The htmlwidget's element id, which its inputs
    #'   and proxies name, read-only.
    element_id = function(value) {
      if (!missing(value)) {
        cli::cli_abort("{.field element_id} is read-only.")
      }
      private$element_id_
    },

    #' @field dependencies The resolved dependencies whose files views may
    #'   ask for: the htmlwidget's, and those custom messages carried,
    #'   read-only.
    dependencies = function(value) {
      if (!missing(value)) {
        cli::cli_abort("{.field dependencies} is read-only.")
      }
      c(private$render_$dependencies, private$dependencies_)
    },

    #' @field render The `render` message for the views, and the resolved
    #'   dependencies it lists, read-only. For the views.
    render = function(value) {
      if (!missing(value)) {
        cli::cli_abort("{.field render} is read-only.")
      }
      private$render_
    }
  ),

  private = list(
    id_ = NULL,
    htmlwidget_ = NULL,
    element_id_ = NULL,
    render_ = NULL,
    views_ = NULL,
    callbacks_ = NULL,
    inputs_ = NULL,
    sent_ = NULL,
    log_ = list(),
    dependencies_ = list(),
    on_close_ = list(),
    on_close_count_ = 0L,

    custom_data = function(type, message) {
      list(
        method = "custom",
        type = type,
        message = custom_message(message, self)
      )
    },

    # The element id is the widget's, rather than one that htmlwidgets draws
    # at random, so that inputs named after it are known.
    set_htmlwidget = function(htmlwidget) {
      if (!inherits(htmlwidget, "htmlwidget")) {
        cli::cli_abort("{.arg htmlwidget} must be an htmlwidget.")
      }
      if (!is.null(private$element_id_)) {
        # A replacement keeps the element id that proxies address.
        htmlwidget$elementId <- private$element_id_
      } else if (is.null(htmlwidget$elementId)) {
        htmlwidget$elementId <- paste0(
          "htmlwidget-",
          gsub("-", "", private$id_)
        )
      }
      private$htmlwidget_ <- htmlwidget
      private$element_id_ <- htmlwidget$elementId
      private$render_ <- widget_render(htmlwidget)
    }
  )
)

# A call for each view, from broadcast()'s method: a function of the view,
# or the name of a method of WidgetView. An error for one view is a warning.
view_call <- function(method, ..., view_class = WidgetView) {
  args <- rlang::list2(...)
  if (is.character(method) && length(method) == 1L) {
    name <- method
    if (!r6_has_method(view_class, name)) {
      cli::cli_abort(
        "{.cls {view_class$classname}} has no method {.fn {name}}."
      )
    }
    method <- function(view, ...) view[[name]](...)
  } else if (!is.function(method)) {
    cli::cli_abort(
      "{.arg method} must be a function or the name of a method."
    )
  }
  function(view) {
    tryCatch(
      rlang::exec(method, view, !!!args),
      error = function(e) {
        cli::cli_warn("Broadcasting to a view failed.", parent = e)
      }
    )
    invisible(NULL)
  }
}

# Whether an R6 class, or one it inherits from, is `classname`.
r6_inherits <- function(generator, classname) {
  while (inherits(generator, "R6ClassGenerator")) {
    if (identical(generator$classname, classname)) {
      return(TRUE)
    }
    generator <- generator$get_inherit()
  }
  FALSE
}

# Whether an R6 class, or one it inherits from, has a public method `name`.
r6_has_method <- function(generator, name) {
  while (inherits(generator, "R6ClassGenerator")) {
    if (is.function(generator$public_methods[[name]])) {
      return(TRUE)
    }
    generator <- generator$get_inherit()
  }
  FALSE
}

# An input's name, without the element id that widgets put in front of it,
# and without its type, after ":", as in DT's "<id>_cell_clicked:DT.cellInfo".
# reactable puts "__reactable__" between the two, as in
# "<id>__reactable__selected".
input_name <- function(name, element_id) {
  name <- sub(":.*$", "", name)
  for (separator in c("__reactable__", "_")) {
    prefix <- paste0(element_id, separator)
    if (startsWith(name, prefix)) {
      return(substring(name, nchar(prefix) + 1L))
    }
  }
  name
}

# Call an input callback with the arguments it has, among value and view.
# An error in it is a warning: the other callbacks still run.
callback_call <- function(callback, value, view, input) {
  arguments <- names(formals(callback))
  args <- list(value = value, view = view)
  if (!"..." %in% arguments) {
    args <- args[intersect(names(args), arguments)]
  }
  tryCatch(
    rlang::exec(callback, !!!args),
    error = function(e) {
      cli::cli_warn(
        "A callback for input {.val {input}} failed.",
        parent = e
      )
    }
  )
}

#' A view of a widget
#'
#' @description
#' A `WidgetView` is a page's view of a [Widget], over a comm that the page
#' opened. It is created by the widget, when the page opens the comm.
#'
#' @export
WidgetView <- R6::R6Class(
  "WidgetView",

  public = list(
    #' @description Make a view of a widget, over a comm.
    #'
    #' @param widget A [Widget].
    #' @param comm The comm that the page opened.
    initialize = function(widget, comm) {
      private$widget_ <- widget
      private$comm_ <- comm
      comm$on_message(function(message) {
        private$handle_message(message$content$data)
      })
      comm$on_close(function(message) {
        private$forget()
      })
    },

    #' @description Send the view the widget's `render` message.
    render = function() {
      self$send_data(private$widget_$render$message)
    },

    #' @description Send a custom message to this view only.
    #'
    #' @param type The message's type.
    #' @param message The message, sent as JSON as Shiny sends it. HTML
    #'   dependencies in it are sent as entries of the manifest.
    send = function(type, message) {
      self$send_data(list(
        method = "custom",
        type = type,
        message = custom_message(message, self$widget)
      ))
    },

    #' @description Send data over the comm.
    #' @param data A list, sent as JSON.
    #' @param buffers A list of raw vectors.
    send_data = function(data, buffers = list()) {
      if (self$is_closed()) {
        cli::cli_abort(
          "Can't send to a closed {.cls WidgetView}.",
          class = "jupyter_htmlwidgets_closed_view"
        )
      }
      private$comm_$send(data = data, buffers = buffers)
      invisible(self)
    },

    #' @description Close the view, and its comm.
    close = function() {
      if (!self$is_closed()) {
        comm <- private$comm_
        private$forget()
        comm$close()
      }
      invisible(self)
    },

    #' @description Whether the view is closed.
    is_closed = function() {
      is.null(private$comm_)
    },

    #' @description Print a short description of the view.
    #' @param ... Unused.
    print = function(...) {
      cli::cat_line(
        "<WidgetView comm=",
        if (self$is_closed()) "closed" else private$comm_$id,
        ">"
      )
      invisible(self)
    }
  ),

  active = list(
    #' @field widget The [Widget], read-only.
    widget = function(value) {
      if (!missing(value)) {
        cli::cli_abort("{.field widget} is read-only.")
      }
      private$widget_
    },

    #' @field comm The comm, read-only. `NULL` once closed.
    comm = function(value) {
      if (!missing(value)) {
        cli::cli_abort("{.field comm} is read-only.")
      }
      private$comm_
    }
  ),

  private = list(
    widget_ = NULL,
    comm_ = NULL,

    handle_message = function(data) {
      if (self$is_closed() || !is.list(data) || !is.character(data$method)) {
        return(invisible(NULL))
      }
      switch(
        data$method,
        input = private$widget_$handle_input(
          data$name,
          data$value,
          self,
          priority = data$priority
        ),
        files = private$send_files(data),
        rendered = NULL
      )
      invisible(NULL)
    },

    # The files a page asks for, over the comm, where the Jupyter server
    # can't serve them: their bytes as buffers, each file with the index of
    # its buffer. Only the files of the widget's dependencies are served.
    send_files = function(data) {
      dependencies <- private$widget_$dependencies
      buffers <- list()

      files <- lapply(json_records(data$files), function(request) {
        answer <- request[c("dependency", "version", "path")]
        dependency <- Find(
          function(d) {
            identical(d$name, request$dependency) &&
              identical(d$version, request$version)
          },
          dependencies
        )
        path <- if (!is.null(dependency)) {
          dependency_file_path(dependency, request$path)
        }
        if (is.null(path)) {
          answer$error <- "not-found"
        } else {
          answer$hash <- file_hash(path)
          answer$buffer <- length(buffers)
          buffers[[length(buffers) + 1L]] <<- file_read(path)
        }
        answer
      })

      self$send_data(
        list(method = "files", request = data$request, files = files),
        buffers = buffers
      )
    },

    forget = function() {
      if (!is.null(private$comm_)) {
        private$widget_$remove_view(private$comm_$id)
        private$comm_ <- NULL
      }
    }
  )
)

# The kernel parses messages with jsonlite::fromJSON(), which makes an
# array of objects a data frame: its records, as lists.
json_records <- function(x) {
  if (is.data.frame(x)) {
    return(lapply(seq_len(nrow(x)), function(i) as.list(x[i, , drop = FALSE])))
  }
  if (is.list(x)) x else list()
}

# The comm target that pages open views on, registered when a widget is
# shown: a page shows widgets of this kernel only once one has been.
comm_target_register <- function() {
  hera::comm_register_target(widget_comm_target, comm_target_open)
}

comm_target_open <- function(comm, message) {
  data <- message$content$data

  if (!identical(as.integer(data$version), widget_protocol_version)) {
    comm$close(
      data = list(
        reason = "unsupported-version",
        versions = list(widget_protocol_version)
      )
    )
    return(invisible(NULL))
  }

  id <- data$widget_id
  widget <- if (is.character(id) && length(id) == 1L) {
    the$widgets[[id]]
  }
  if (is.null(widget)) {
    comm$close(data = list(reason = "unknown-widget"))
    return(invisible(NULL))
  }

  widget$add_view(comm)
  invisible(NULL)
}
