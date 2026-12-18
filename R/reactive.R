#' Widgets in Shiny's reactivity
#'
#' @description
#' Where shiny is loaded, a widget's inputs are reactive, as `input` is in
#' a Shiny app: an observer, a reactive expression or a reactive widget
#' that reads `widget$inputs$bounds` runs again when the bounds change.
#' Read outside of them, at the top level of a cell, inputs are their last
#' value.
#'
#' ```r
#' library(shiny)
#'
#' map <- as_widget(leaflet::addTiles(leaflet::leaflet()))
#' map
#'
#' observe(print(map$inputs$zoom))
#' ```
#'
#' `reactive_widget()` makes a widget from an expression that gives an
#' htmlwidget, as Shiny's render functions do: it gives the widget a new
#' htmlwidget each time the reactive values it reads change. It stops when
#' the widget is closed.
#'
#' ```r
#' table <- reactive_widget({
#'   DT::datatable(quakes_in(map$inputs$bounds))
#' })
#' table
#' ```
#'
#' Reactivity runs as in Shiny's console mode (see
#' [shiny::reactiveConsole()]): observers run after each top-level
#' expression of a cell, and after an input arrives, between cells.
#'
#' @param expr An expression that gives an htmlwidget. It may read
#'   reactive values, as the inputs of other widgets.
#' @param env The environment in which to evaluate `expr`.
#'
#' @returns A [Widget].
#'
#' @export
reactive_widget <- function(expr, env = rlang::caller_env()) {
  rlang::check_installed("shiny", "for reactive widgets.")
  quo <- rlang::new_quosure(rlang::enexpr(expr), env)

  widget <- NULL
  error <- NULL
  observer <- shiny::observe(
    {
      if (is.null(widget)) {
        # The first run's error is the caller's.
        htmlwidget <- tryCatch(rlang::eval_tidy(quo), error = function(e) {
          error <<- e
          NULL
        })
        if (!is.null(htmlwidget)) {
          widget <<- Widget$new(htmlwidget)
        }
      } else {
        widget$update(rlang::eval_tidy(quo))
      }
    },
    label = "reactive_widget"
  )
  # The first run makes the widget, now: it is shown next.
  flush_run()

  if (is.null(widget)) {
    observer$destroy()
    cli::cli_abort("Can't make the reactive widget.", parent = error)
  }
  widget$on_close(observer$destroy)
  widget
}

# A widget's inputs, as `widget$inputs` gives them: a read-only list, whose
# elements are reactive where shiny is loaded.
new_widget_inputs <- function(get, names) {
  structure(list(get = get, names = names), class = "widget_inputs")
}

#' @export
`$.widget_inputs` <- function(x, name) {
  .subset2(x, "get")(name)
}

#' @export
`[[.widget_inputs` <- function(x, i, ...) {
  .subset2(x, "get")(i)
}

#' @export
`$<-.widget_inputs` <- function(x, name, value) {
  cli::cli_abort("A widget's inputs are read-only.")
}

#' @export
`[[<-.widget_inputs` <- `$<-.widget_inputs`

#' @export
names.widget_inputs <- function(x) {
  .subset2(x, "names")()
}

#' @export
length.widget_inputs <- function(x) {
  length(names(x))
}

#' @export
as.list.widget_inputs <- function(x, ...) {
  names <- names(x)
  stats::setNames(lapply(names, function(name) x[[name]]), names)
}

#' @export
print.widget_inputs <- function(x, ...) {
  utils::str(as.list(x), give.attr = FALSE)
  invisible(x)
}

# The reactive signal of an input: a counter that changes each time the
# input arrives with a new value, or as an event. Created when it is first
# read, where shiny is loaded: until then, nothing depends on it.
input_signal <- function(signals, name) {
  if (!isNamespaceLoaded("shiny")) {
    return(NULL)
  }
  signals[[name]] %||%
    (signals[[name]] <- shiny::reactiveVal(0L, label = paste0("input ", name)))
}

input_depend <- function(signal) {
  if (is.null(signal)) {
    return(invisible())
  }
  # Outside of observers and reactive expressions, as at the top level of a
  # cell, the input is read as a plain value, as in shiny::reactiveConsole().
  op <- options(shiny.suppressMissingContextError = TRUE)
  on.exit(options(op))
  signal()
  invisible()
}

input_invalidate <- function(signals, name) {
  signal <- signals[[name]]
  if (!is.null(signal)) {
    signal(shiny::isolate(signal()) + 1L)
  }
}

# Run Shiny's pending observers, where shiny is loaded. shiny doesn't
# export it: shiny::reactiveConsole() runs it from a task callback, which
# doesn't run between cells, when inputs arrive.
reactive_flush <- function() {
  if (isNamespaceLoaded("shiny")) {
    utils::getFromNamespace("flushReact", "shiny")()
  } else {
    FALSE
  }
}
