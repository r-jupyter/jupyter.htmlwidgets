# A widget with an open view, and a function that sets its inputs as the
# page does.
local_input_widget <- function(.local_envir = parent.frame()) {
  kernel <- local_live_kernel(.local_envir = .local_envir)
  widget <- as_widget(fake_htmlwidget())
  withr::defer(widget$close(), envir = .local_envir)
  hera::display(widget)
  comm <- open_view(kernel, widget$id)
  list(
    widget = widget,
    input = function(name, value, priority = NULL) {
      kernel$frontend_send(
        comm,
        list(
          method = "input",
          name = paste0(widget$element_id, "_", name),
          value = value,
          priority = priority
        )
      )
    }
  )
}

local_input_handler <- function(type, fun, .local_envir = parent.frame()) {
  shiny::registerInputHandler(type, fun, force = TRUE)
  withr::defer(shiny::removeInputHandler(type), envir = .local_envir)
}

test_that("json_unsimplify() gives the lists that Shiny's handlers get", {
  expect_unsimplified <- function(json) {
    expect_identical(
      json_unsimplify(jsonlite::fromJSON(json)),
      jsonlite::fromJSON(json, simplifyVector = FALSE)
    )
  }
  expect_unsimplified('1')
  expect_unsimplified('null')
  expect_unsimplified('[]')
  expect_unsimplified('[1, 2]')
  expect_unsimplified('["a", "b"]')
  expect_unsimplified('[[1, 2], [3, 4]]')
  expect_unsimplified('[[1], [2]]')
  expect_unsimplified('[[[1, 2], [3, 4]], [[5, 6], [7, 8]]]')
  expect_unsimplified('{"a": 1, "b": [1, 2], "c": {"d": "e"}}')
  expect_unsimplified('[{"row": 1, "value": "a"}, {"row": 2, "value": "b"}]')
  expect_unsimplified('[{"a": {"b": 1}, "c": [1, 2]}]')
  expect_unsimplified(
    '[{"a": {"b": 1}, "c": [1, 2]}, {"a": {"b": 2}, "c": [3, 4]}]'
  )
})

test_that("json_unsimplify() can't tell an array of one from its element", {
  expect_identical(json_unsimplify(jsonlite::fromJSON("[1]")), 1L)
})

test_that("the handler registered with Shiny makes a typed input's value", {
  skip_if_not_installed("shiny")
  calls <- list()
  local_input_handler("test.type", function(value, session, name) {
    calls[[length(calls) + 1L]] <<- list(value, session, name)
    "converted"
  })
  live <- local_input_widget()
  received <- NULL
  on_input(live$widget, "x", function(value) received <<- c(received, value))

  live$input("x:test.type", list(1, 2))
  expect_identical(received, "converted")
  expect_identical(live$widget$inputs$x, "converted")
  expect_identical(calls[[1]][[1]], list(1L, 2L))
  expect_s3_class(calls[[1]][[2]], "WidgetSession")
  expect_identical(calls[[1]][[3]], paste0(live$widget$element_id, "_x"))

  # The same value again is skipped, although the handler changed it, and
  # another isn't, although the handler makes the same of it.
  live$input("x:test.type", list(1, 2))
  expect_length(calls, 1L)
  live$input("x:test.type", list(1, 3))
  expect_length(received, 2L)
  live$input("x:test.type", list(1, 3), priority = "event")
  expect_length(received, 3L)
})

test_that("a handler may give NULL", {
  skip_if_not_installed("shiny")
  local_input_handler("test.null", function(value, ...) NULL)
  live <- local_input_widget()
  ran <- FALSE
  on_input(live$widget, "x", function(value) ran <<- is.null(value))

  live$input("x:test.null", 1)
  expect_true(ran)
})

test_that("DT's selected cells are a matrix, with a row for each", {
  skip_if_not_installed("shiny")
  live <- local_input_widget()

  live$input("cells_selected:shiny.matrix", list(list(1, 5), list(2, 3)))
  expect_equal(live$widget$inputs$cells_selected, cbind(c(1, 5), c(2, 3)))
  live$input("cells_selected:shiny.matrix", list(list(4), list(2)))
  expect_equal(live$widget$inputs$cells_selected, cbind(4, 2))
  live$input("cells_selected:shiny.matrix", list())
  expect_identical(dim(live$widget$inputs$cells_selected), c(0L, 0L))
})

test_that("DT's edited cells are a data frame, without renderDT()", {
  live <- local_input_widget()

  live$input(
    "cell_edit:DT.cellInfo",
    list(
      list(row = 1, col = 2, value = "a"),
      list(row = 3, col = 2, value = "b")
    ),
    priority = "event"
  )
  expect_equal(
    live$widget$inputs$cell_edit,
    data.frame(row = c(1, 3), col = c(2, 2), value = c("a", "b"))
  )
})

test_that("an input whose type has no handler keeps its value", {
  live <- local_input_widget()

  expect_warning(live$input("x:test.unknown", 1), "test.unknown")
  expect_identical(live$widget$inputs$x, 1L)
})

test_that("an input whose handler fails is ignored, with a warning", {
  skip_if_not_installed("shiny")
  local_input_handler("test.fails", function(value, ...) stop("boom"))
  live <- local_input_widget()
  ran <- FALSE
  on_input(live$widget, "x", function() ran <<- TRUE)

  expect_warning(live$input("x:test.fails", 1), "x:test.fails")
  expect_false(ran)
  expect_null(live$widget$inputs$x)
})
