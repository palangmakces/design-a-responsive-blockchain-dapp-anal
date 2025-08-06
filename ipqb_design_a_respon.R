# Load necessary libraries
library(jsonlite)
library(reactable)
library(reshape2)
library(ggplot2)
library(shiny)

# Define API endpoint for blockchain data
api_endpoint <- "https://api.blockchain.com/v3/"

# Define function to fetch blockchain data
fetch_data <- function(endpoint) {
  jsonlite::fromJSON(paste0(api_endpoint, endpoint))
}

# Define function to analyze blockchain data
analyze_data <- function(data) {
  # Reshape data for analysis
  data_reshaped <- reshape2::melt(data, id.vars = "block_number")
  
  # Calculate summary statistics
  summary_stats <- data_reshaped %>% 
    group_by(variable) %>% 
    summarise(mean = mean(value), median = median(value), sd = sd(value))
  
  # Create interactive visualization
  reactable(summary_stats, format = list(
    mean = formatocurrency(), 
    median = formato_currency(), 
    sd = formato_currency()
  ))
}

# Define Shiny UI
ui <- fluidPage(
  titlePanel("Responsive Blockchain dApp Analyzer"),
  sidebarLayout(
    sidebarPanel(
      textInput("endpoint", "Enter API endpoint", "blocks/latest"),
      actionButton("analyze", "Analyze")
    ),
    mainPanel(
      reactableOutput("analysis")
    )
  )
)

# Define Shiny server
server <- function(input, output) {
  data <- eventReactive(input$analyze, {
    fetch_data(input$endpoint)
  })
  
  output$analysis <- renderReactable({
    analyze_data(data())
  })
}

# Run Shiny app
shinyApp(ui = ui, server = server)