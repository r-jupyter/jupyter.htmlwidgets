# AGENTS.md

Instructions for coding agents and contributors.

## What this is

The R package `jupyter.htmlwidgets`: [htmlwidgets](https://www.htmlwidgets.org/)
in Jupyter, through the [xeus-r](https://github.com/jupyter-xeus/xeus-r)
kernel and the JupyterLab extension
[jupyterlab-r-htmlwidget](https://github.com/r-jupyter/jupyterlab-r-htmlwidget),
which renders them. It moved here from the extension's repository
(r-jupyter/jupyterlab-r-htmlwidget#31), with its history.

- `R/widget.R`: the registry of live widgets, the `Widget` and
  `WidgetView` classes, and the comm target that pages open views on.
- `R/manifest.R`: the `render` message, the manifest of a widget's
  dependencies, and the files a page may ask for.
- `R/display.R`: `mime_bundle()` methods: the live output, or text that
  says what is missing.
- `R/api.R`: `as_widget()`, `on_input()`, `update_widget()`.
- `R/inputs.R`: the types of inputs, and their handlers, Shiny's or ours.
- `R/reactive.R`: inputs in Shiny's reactivity, and `reactive_widget()`.
- `R/session.R`: `widget_session()`, the Shiny-like session that the
  proxies of widget packages use, and its flushes.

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
  [hera](https://github.com/r-jupyter/hera) (`>= 1.0.0`):
  `comm_register_target()`, `xeusr_has_capability("comm")`, and
  `frontend_has("r-jupyter.htmlwidget", protocol = 1)` before showing a
  widget live. hera represents no class itself: this package represents
  htmlwidgets, and says what users need to install.
- Widgets never render statically. Where there are no comms, as outside
  a kernel, widgets and htmlwidgets show as text; where no frontend
  announced the extension, the text names the extension.
- Pages open the comms, with a widget's id: the comm target is
  registered when a widget is shown, not when the package loads. Widgets
  live in a registry until they are closed, and their ids don't use R's
  random numbers, which notebooks seed.
- The kernel parses comm messages with `jsonlite::fromJSON()`, which
  simplifies: an array of objects arrives as a data frame. Shiny's input
  handlers expect unsimplified lists: `json_unsimplify()`.
- It registers `mime_bundle()` and `mime_types()` methods for `Widget`
  and `htmlwidget` on hera's generics.
- Custom messages are sent as Shiny sends them: its `toJSON()` settings,
  `NULL` as `null`. Proxies rely on it.
- Sessions flush, as Shiny does after an observer, from a task callback
  after each top-level expression (xeus-r runs them), and after an
  input's callbacks, which run between cells.
- Tests play the frontend with `hera::local_mock_kernel()`.
- It must load outside a kernel.
- `R (>= 4.6.0)` in DESCRIPTION and the oldest R in
  `.github/workflows/R-CMD-check.yaml` change together.
