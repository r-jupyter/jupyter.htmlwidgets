# A Shiny app that shares data with the notebook that runs it, over the
# "socket" transport: run_app(dir, transport = "socket"). Cells set `data`
# with app$set(data = ), as an R value, and read what the app makes of it as
# app$inputs$rows and app$inputs$classes, also with no page open.
library(shiny)
library(jupyter.htmlwidgets)

# The app's process holds these: all its sessions share them.
data <- notebook_value("data", default = data.frame(x = 1:3))
notebook_expose(
  rows = reactive(nrow(data())),
  classes = reactive(vapply(data(), function(x) class(x)[[1]], ""))
)

ui <- fluidPage(
  h4(textOutput("size")),
  tableOutput("table")
)

server <- function(input, output, session) {
  output$size <- renderText(sprintf("%d rows", nrow(data())))
  output$table <- renderTable(utils::head(data()))
}

shinyApp(ui, server)
