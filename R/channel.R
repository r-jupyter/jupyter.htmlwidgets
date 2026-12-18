# Transport B: a socket between the kernel and the app's process, for the
# values that cross between them, as R values. The kernel listens, starts
# the app, and the app connects before Shiny starts, with a token. The
# socket is nanonext's "pair": one peer each side, whole messages, R values
# serialized.
#
# Messages:
# * from the kernel: list(kind = "value", name, value);
# * from the app: list(kind = "hello", token), then
#   list(kind = "expose", name, value).
#
# Each side reads from later's event loop: the app's in Shiny's, the
# kernel's where the kernel runs R's event handlers while idle. The kernel
# also reads after each top-level expression, where it doesn't.

channel_write <- function(socket, message) {
  result <- nanonext::send(socket, message, mode = "serial", block = TRUE)
  if (nanonext::is_error_value(result)) {
    cli::cli_abort("Can't send to the app: {nanonext::nng_error(result)}.")
  }
  invisible()
}

# The messages that have arrived, without waiting for others.
channel_read_all <- function(socket) {
  messages <- list()
  repeat {
    message <- nanonext::recv(socket, mode = "serial", block = FALSE)
    if (nanonext::is_error_value(message)) {
      break
    }
    messages[[length(messages) + 1L]] <- message
  }
  messages
}

# Calls `fun` with the messages that arrive, every `interval` seconds, from
# later's event loop, until the function it returns is called.
channel_poll <- function(socket, fun, interval = 0.05) {
  active <- TRUE
  poll <- function() {
    if (!active) {
      return()
    }
    for (message in channel_read_all(socket)) {
      tryCatch(fun(message), error = function(e) {
        cli::cli_warn("A message from the app failed.", parent = e)
      })
    }
    later::later(poll, interval)
  }
  later::later(poll, interval)
  function() {
    active <<- FALSE
    invisible()
  }
}

# The kernel's side ---------------------------------------------------------

channel_listen <- function() {
  url <- sprintf("tcp://127.0.0.1:%d", httpuv::randomPort())
  list(
    url = url,
    token = paste(sample(c(letters, 0:9), 32, replace = TRUE), collapse = ""),
    socket = nanonext::socket("pair", listen = url)
  )
}

# The socket, once the app's process says hello with its token.
channel_accept <- function(listening, timeout) {
  socket <- listening$socket
  hello <- nanonext::recv(socket, mode = "serial", block = timeout * 1000)
  if (
    nanonext::is_error_value(hello) ||
      !identical(hello$kind, "hello") ||
      !identical(hello$token, listening$token)
  ) {
    close(socket)
    cli::cli_abort("The app's process didn't connect with its token.")
  }
  socket
}

# The app's side ------------------------------------------------------------

# Connects the app's process to the kernel, before Shiny starts: the values
# that cells set arrive in a reactive value of the process, which all the
# app's sessions share.
channel_connect <- function(url, token) {
  socket <- nanonext::socket("pair", dial = url)
  channel_write(socket, list(kind = "hello", token = token))
  the$channel <- socket
  the$notebook_values <- shiny::reactiveValues()
  channel_poll(socket, function(message) {
    if (identical(message$kind, "value")) {
      the$notebook_values[[message$name]] <- message$value
    }
  })
  invisible()
}
