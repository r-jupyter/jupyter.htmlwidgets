# as_widget() and friends check their arguments

    Code
      as_widget(1)
    Condition
      Error in `as_widget()`:
      ! `x` must be an htmlwidget or a <Widget>.
    Code
      widget$update(1)
    Condition
      Error in `private$set_htmlwidget()`:
      ! `htmlwidget` must be an htmlwidget.

