# AGENTS.md

Instructions for coding agents and contributors.

## What this is

The R package `jupyter.htmlwidgets`: [htmlwidgets](https://www.htmlwidgets.org/)
in Jupyter, through the [xeus-r](https://github.com/jupyter-xeus/xeus-r)
kernel and the JupyterLab extension
[jupyterlab-r-htmlwidget](https://github.com/r-jupyter/jupyterlab-r-htmlwidget),
which renders them. It moved here from the extension's repository
(r-jupyter/jupyterlab-r-htmlwidget#31), with its history.

- `R/htmlwidget.R`: the `Widget` and `WidgetView` classes, the comm, and
  `mime_bundle()` methods.
- `R/http.R`: a loopback HTTP server for the widgets' dependencies.

## Build and check

```r
devtools::document()
devtools::check()
```

Format with [Air](https://posit-dev.github.io/air/) (`air format .`); CI
checks it.

## Invariants

- The comm to the extension is a contract between two packages released
  separately: [PROTOCOL.md](https://github.com/r-jupyter/jupyterlab-r-htmlwidget/blob/main/PROTOCOL.md),
  in the extension's repository. A change that an older side would
  misunderstand gets a new protocol version (`widget_protocol_version`
  here, `PROTOCOL_VERSIONS` in the extension), and PROTOCOL.md first.
- The package uses the kernel only through
  [hera](https://github.com/r-jupyter/hera) (`>= 0.7.0.9000`):
  `comm_new()`, and `xeusr_has_capability("comm")` before showing a
  widget. Where there are no comms, as outside a kernel, widgets and
  htmlwidgets show as a standalone `text/html` page, the one hera makes
  for htmltools tags from `htmltools::as.tags()`. Live outputs don't
  carry it (an open question in r-jupyter/roadmap#14).
- It registers `mime_bundle()` and `mime_types()` methods for `Widget`,
  `WidgetView` and `htmlwidget` on hera's generics.
- It must load outside a kernel.
- `R (>= 4.5.0)` in DESCRIPTION and the oldest R in
  `.github/workflows/R-CMD-check.yaml` change together.
