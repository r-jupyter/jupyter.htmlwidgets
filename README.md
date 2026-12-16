# jupyter.htmlwidgets

<!-- badges: start -->
[![Lifecycle: experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![R-CMD-check](https://github.com/r-jupyter/jupyter.htmlwidgets/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/r-jupyter/jupyter.htmlwidgets/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

jupyter.htmlwidgets shows [htmlwidgets](https://www.htmlwidgets.org/),
such as leaflet maps or DT tables, as live widgets in Jupyter notebooks
that run the [xeus-r](https://github.com/jupyter-xeus/xeus-r) kernel.
Widgets can send inputs back to R and receive custom messages from it,
as they would in Shiny, without a Shiny server.

It works with the JupyterLab extension
[jupyterlab-r-htmlwidget](https://github.com/r-jupyter/jupyterlab-r-htmlwidget),
which renders the widgets. Outside a kernel, widgets show as a
standalone page, with their dependencies inlined: they render, but send
nothing back to R. Where the extension is not installed, they show as
text.

## Installation

jupyter.htmlwidgets needs xeus-r 0.12.0 or later, and
[hera](https://github.com/r-jupyter/hera). Install the development
versions from GitHub:

``` r
# install.packages("pak")
pak::pak("r-jupyter/jupyter.htmlwidgets")
```

and the JupyterLab extension:

``` sh
pip install jupyterlab_r_htmlwidget
```

## Usage

Load the package, then print an htmlwidget as usual:

``` r
library(jupyter.htmlwidgets)
library(leaflet)

leaflet() |>
  addTiles() |>
  setView(lng = 3.8767, lat = 43.6108, zoom = 12)
```

`Widget` and `WidgetView` are R6 classes to build on, for widgets that
react to inputs or send custom messages. The
[examples](https://github.com/r-jupyter/jupyterlab-r-htmlwidget/tree/main/examples)
show a map that searches as it moves, and a table that filters a map.

## How it works

Each view of a widget has a comm to the extension. The extension asks
for the htmlwidgets runtime, the widget's dependencies and its markup,
and sends inputs back. The messages are versioned, so that the package
and the extension are released separately:
[PROTOCOL.md](https://github.com/r-jupyter/jupyterlab-r-htmlwidget/blob/main/PROTOCOL.md)
in the extension's repository is the contract between them.
