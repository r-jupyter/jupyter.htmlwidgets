# The types of inputs. A widget may set an input with a type after ":", as
# DT's "<id>_cells_selected:shiny.matrix": in Shiny, the handler registered
# for the type, with shiny::registerInputHandler(), makes the input's value.

# The type in an input's name, or NULL.
input_type <- function(name) {
  parts <- strsplit(name, ":", fixed = TRUE)[[1]]
  if (length(parts) > 1L && nzchar(parts[[2]])) parts[[2]]
}

# An input's value, made by the handler for its type. Handlers are called
# as Shiny calls them: with the value, the session, and the input's name
# without its type.
input_convert <- function(name, value, widget) {
  type <- input_type(name)
  if (is.null(type)) {
    return(value)
  }

  handler <- input_handler(type)
  if (is.null(handler)) {
    cli::cli_warn(
      c(
        "No input handler for type {.val {type}}: inputs of this type keep the value the widget sent.",
        i = if (!requireNamespace("shiny", quietly = TRUE)) {
          "Input handlers need the {.pkg shiny} package."
        }
      ),
      .frequency = "once",
      .frequency_id = paste0("jupyter_htmlwidgets_input_type_", type)
    )
    return(value)
  }

  handler(
    json_unsimplify(value),
    widget_session(widget),
    sub(":.*$", "", name)
  )
}

# The handler for a type: the one registered with Shiny, which has no
# function to get it, or else one of ours.
input_handler <- function(type) {
  if (requireNamespace("shiny", quietly = TRUE)) {
    handlers <- asNamespace("shiny")[["inputHandlers"]]
    if (!is.null(handlers) && handlers$containsKey(type)) {
      return(handlers$get(type))
    }
  }
  input_handlers[[type]]
}

# Handlers that packages register only in a Shiny app: DT registers its own
# when renderDT() is called. A data frame, with a row for each cell.
input_handlers <- list(
  DT.cellInfo = function(value, ...) {
    do.call(rbind, lapply(value, as.data.frame))
  }
)

# The kernel parses messages with jsonlite::fromJSON(), which simplifies
# arrays to vectors, matrices and data frames. Shiny doesn't, and handlers
# expect its lists. An array of one number or string can't be told from the
# number or string itself, and stays as it is.
json_unsimplify <- function(x) {
  if (is.data.frame(x)) {
    return(lapply(seq_len(nrow(x)), function(i) {
      lapply(as.list(x), function(column) {
        if (is.data.frame(column)) {
          json_unsimplify(column[i, , drop = FALSE])[[1]]
        } else if (!is.null(dim(column))) {
          json_unsimplify(asplit(column, 1)[[i]])
        } else {
          json_unsimplify(column[[i]])
        }
      })
    }))
  }
  if (length(dim(x)) > 1L) {
    return(unname(lapply(asplit(x, 1), json_unsimplify)))
  }
  if (is.list(x)) {
    return(lapply(x, json_unsimplify))
  }
  if (length(x) > 1L || !is.null(dim(x))) as.list(as.vector(x)) else x
}
