library(shiny)

ui <- fluidPage(
  "Hello, world!"
)

server <- function(input, output, session) {}

# Run the application
shinyApp(ui = ui, server = server)
