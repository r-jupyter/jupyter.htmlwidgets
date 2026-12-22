#' Listen to a live htmlwidget, and drive it
#'
#' @description
#' Printing an htmlwidget shows it live, where the notebook's frontend
#' renders it. `as_widget()` makes a [Widget] from it, to keep a handle on
#' it: printing the widget shows it, and every output of it is a view of the
#' same widget.
#'
#' * `on_input()` calls `callback` when the htmlwidget sets an input, as it
#'   does in Shiny: leaflet sets `bounds`, `zoom` and `click`, DT
#'   `rows_selected`. The widget keeps the last value of each input, in
#'   `$inputs`.
#' * `update_widget()` gives the widget a new htmlwidget, which all its
#'   views render.
#'
#' @section Input types:
#' Widgets may give an input a type, as DT does for `cells_selected`. As in
#' Shiny, the handler registered for the type with
#' `shiny::registerInputHandler()` makes the input's value: a matrix for
#' `cells_selected`. This needs the shiny package. DT's `cell_edit` is a data
#' frame, as in Shiny, without it too. An input whose type has no handler
#' keeps the value that the widget sent.
#'
#' @param x An htmlwidget, or a [Widget].
#' @param widget A [Widget].
#' @param name The name of the input, without the htmlwidget's element id:
#'   `"bounds"` for leaflet's `<id>_bounds`.
#' @param callback A function with arguments among `value`, the input's
#'   value, and `view`, the [WidgetView] it comes from. `NULL` removes the
#'   input's callbacks.
#' @param htmlwidget An htmlwidget.
#'
#' @returns
#' * `as_widget()`: a [Widget].
#' * `on_input()`, `update_widget()`: `widget`, invisibly.
#'
#' @examples
#' if (requireNamespace("leaflet", quietly = TRUE)) {
#'   m <- as_widget(leaflet::addTiles(leaflet::leaflet()))
#'   on_input(m, "bounds", function(value) str(value))
#'   m
#'   m$close()
#' }
#'
#' @export
as_widget <- function(x) {
  if (inherits(x, "Widget")) {
    return(x)
  }
  if (!inherits(x, "htmlwidget")) {
    cli::cli_abort("{.arg x} must be an htmlwidget or a {.cls Widget}.")
  }
  Widget$new(x)
}

#' @rdname as_widget
#' @export
on_input <- function(widget, name, callback) {
  check_widget(widget)
  widget$on(name, callback)
}

#' @rdname as_widget
#' @export
update_widget <- function(widget, htmlwidget) {
  check_widget(widget)
  widget$update(htmlwidget)
}

check_widget <- function(widget, call = rlang::caller_env()) {
  if (!inherits(widget, "Widget")) {
    cli::cli_abort("{.arg widget} must be a {.cls Widget}.", call = call)
  }
}
