# Top adverse events | A Shiny app with one input and one plot
# Install once: install.packages(c("shiny", "shinydashboard", "dplyr", "ggplot2", "formatters"))
# From the folder containing this file, run shiny::runApp("top_events_app.R").
rm(list=ls())
library(shiny)
library(shinydashboard)
library(dplyr)
library(ggplot2)

source("~/workshopdemo/functions.R")

header = dashboardHeader(title = "Adverse events")

# The sidebar holds the only input. Its value is available as input$top_n.
sidebar = dashboardSidebar(
  sliderInput("top_n", "Number of event terms",
              min = 1, max = 10, value = 8, step = 1)
)

# The body displays the plot that the server assigns to output$event_plot.
body = dashboardBody(
  plotOutput("event_plot", height = "650px")
)

# 2. UI. dashboardPage() combines the header, sidebar, and body.
ui <- dashboardPage(header,sidebar,body)

# 3. Server. Moving the slider changes input$top_n and redraws event_plot.
server <- function(input, output) {
  output$event_plot <- renderPlot({
    plot_top_events(ex_adae, top_n = input$top_n)
  })
}

shinyApp(ui = ui, server = server)
