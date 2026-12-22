#' Keep a handle on a live htmlwidget
#'
#' @description
#' Printing an htmlwidget shows it live, where the notebook's frontend
#' renders it. `live_widget()` makes a [Widget] from it, to keep a handle on
#' it: printing the widget shows it, and every output of it is a view of the
#' same widget.
#'
#' The handle listens to the htmlwidget, and drives it:
#'
#' * `$on()` calls a function when the htmlwidget sets an input, as it does
#'   in Shiny: leaflet sets `bounds`, `zoom` and `click`, DT
#'   `rows_selected`, reactable `selected`.
#' * `$inputs` has the last value of each input.
#' * `$update()` gives the widget a new htmlwidget, which all its views
#'   render.
#' * `$close()` closes the widget.
#'
#' See [Widget] for all of them, and [widget_session()] to drive a widget
#' with the proxies of its package.
#'
#' @param x An htmlwidget, or a [Widget].
#'
#' @returns A [Widget].
#'
#' @examples
#' if (requireNamespace("leaflet", quietly = TRUE)) {
#'   m <- live_widget(leaflet::addTiles(leaflet::leaflet()))
#'   m$on("bounds", function(value) str(value))
#'   m
#'   m$close()
#' }
#'
#' @export
live_widget <- function(x) {
  if (inherits(x, "Widget")) {
    return(x)
  }
  if (!inherits(x, "htmlwidget")) {
    cli::cli_abort("{.arg x} must be an htmlwidget or a {.cls Widget}.")
  }
  Widget$new(x)
}

check_widget <- function(widget, call = rlang::caller_env()) {
  if (!inherits(widget, "Widget")) {
    cli::cli_abort("{.arg widget} must be a {.cls Widget}.", call = call)
  }
}
