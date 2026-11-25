# Load libraries
library(shiny)
library(bslib)

# UI design

ui <- fluidPage(
  titlePanel("STA304"),
  theme = bs_theme(bg = "#211D25", fg = "#9F4A6C")
)

# Server
server <- function(input, output) {
  
}

# Run 
shinyApp(ui = ui, server = server)

