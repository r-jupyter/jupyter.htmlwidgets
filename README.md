# jupyter.htmlwidgets <img src="man/figures/logo.png" align="right" height="139" alt="" />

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
which renders the widgets. Widgets never render statically: outside a
kernel, or where the extension is not installed, they show as text that
says what is missing.

## Installation

jupyter.htmlwidgets needs xeus-r 1.0.0 or later, and
[hera](https://github.com/r-jupyter/hera) 1.0.0 or later. Install the
development versions from GitHub:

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

`as_widget()` keeps a handle on a widget, to listen to the inputs it
sets, as it would in Shiny, and to give it a new htmlwidget:

``` r
m <- as_widget(leaflet() |> addTiles())
m

on_input(m, "bounds", function(value) str(value))
m$inputs$zoom
update_widget(m, leaflet() |> addTiles() |> setView(2.35, 48.85, 5))
```

An input has one callback: running the cell again, or `on_input()` with
another function, replaces it. `on_input(add = TRUE)` keeps both, and
`on_input(m, "bounds", NULL)` stops listening.

The proxies of widget packages drive a widget as in Shiny, through
`widget_session()`:

``` r
leafletProxy("map", session = widget_session(m)) |>
  flyTo(lng = 3.88, lat = 43.61, zoom = 12)
```

They send their calls after each top-level expression of a cell, as Shiny
sends them after an observer, unless they are made with
`deferUntilFlush = FALSE`.

## How it works

The notebook's output holds the widget's id. Each page that shows it
opens a comm to R, which sends the widget's HTML and the manifest of its
dependencies, and receives its inputs. So a page that is reloaded shows
the widget live again while the kernel runs. The messages are versioned,
so that the package and the extension are released separately:
[PROTOCOL.md](https://github.com/r-jupyter/jupyterlab-r-htmlwidget/blob/main/PROTOCOL.md)
in the extension's repository is the contract between them.
