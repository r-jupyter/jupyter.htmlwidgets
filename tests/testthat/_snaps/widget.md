# as_widget() and friends check their arguments

    Code
      as_widget(1)
    Condition
      Error in `as_widget()`:
      ! `x` must be an htmlwidget or a <Widget>.
    Code
      on_input(1, "x", identity)
    Condition
      Error in `on_input()`:
      ! `widget` must be a <Widget>.
    Code
      update_widget(widget, 1)
    Condition
      Error in `private$set_htmlwidget()`:
      ! `htmlwidget` must be an htmlwidget.

