# a reactive widget whose expression fails is an error

    Code
      reactive_widget(stop("no data"))
    Condition
      Error in `reactive_widget()`:
      ! Can't make the reactive widget.
      Caused by error:
      ! no data

