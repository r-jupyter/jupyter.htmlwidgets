# A Shiny app that talks to the notebook that runs it: cells set `n` with
# app$set(n = ), and read the slider's value as app$inputs$n.
library(shiny)
library(jupyter.htmlwidgets)

ui <- fluidPage(
  notebook_bridge(),
  sliderInput("n", "n", min = 1, max = 100, value = 10),
  textOutput("square")
)

server <- function(input, output, session) {
  n <- notebook_value("n")
  observe(updateSliderInput(session, "n", value = req(n())))
  output$square <- renderText(paste("square:", input$n^2))
  notebook_expose(n = reactive(input$n))
}

shinyApp(ui, server)
