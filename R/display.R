# The MIME type the JupyterLab extension renders, and the texts shown where a
# widget can't be live. Widgets never render statically: without a live view
# they are text that says what is missing.
widget_mime_type <- "application/vnd.r-jupyter.htmlwidget+json"
widget_text <-
  "HTML widget requires the JupyterLab extension jupyterlab-r-htmlwidget."
widget_text_no_comm <-
  "HTML widget requires a Jupyter notebook with the xeus-r kernel."

# A widget is shown live where a frontend announced that it renders it,
# through jupyterlab-frontend-capabilities, and the kernel has comms. Other
# frontends, such as nbconvert, announce nothing.
can_show_widget <- function(mimetypes) {
  widget_mime_type %in%
    mimetypes &&
    hera::xeusr_has_capability("comm") &&
    hera::frontend_has(widget_comm_target, protocol = widget_protocol_version)
}

# The text of a live output, and the text where no frontend renders widgets,
# name the extension: it shows where the extension isn't installed. Without
# comms, the text asks for the kernel.
widget_text_bundle <- function(mimetypes) {
  text <- if (hera::xeusr_has_capability("comm")) {
    widget_text
  } else {
    widget_text_no_comm
  }
  data <- list()
  if ("text/plain" %in% mimetypes) {
    data[["text/plain"]] <- text
  }
  list(data = data, metadata = list())
}

# The live output: the widget's id, which pages open views of.
widget_live_bundle <- function(widget, mimetypes) {
  comm_target_register()
  bundle <- widget_text_bundle(mimetypes)
  bundle$data[[widget_mime_type]] <- list(
    version = widget_protocol_version,
    widget_id = widget$id
  )
  bundle
}

#' @export
mime_types.Widget <- function(x) {
  c("text/plain", widget_mime_type)
}

#' @export
mime_types.htmlwidget <- function(x) {
  c("text/plain", widget_mime_type)
}

#' @export
mime_bundle.Widget <- function(x, mimetypes = mime_types(x), ...) {
  if (!can_show_widget(mimetypes)) {
    return(widget_text_bundle(mimetypes))
  }
  widget_live_bundle(x, mimetypes)
}

#' @export
mime_bundle.htmlwidget <- function(x, mimetypes = mime_types(x), ...) {
  if (!can_show_widget(mimetypes)) {
    return(widget_text_bundle(mimetypes))
  }
  widget_live_bundle(Widget$new(x), mimetypes)
}
