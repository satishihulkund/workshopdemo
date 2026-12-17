# Adverse events and vital signs | Two inputs, one plot, and one summary table
# Install once: install.packages(c("shiny", "shinydashboard", "dplyr", "tidyr", "ggplot2", "formatters", "gt"))
# From the folder containing this file, run shiny::runApp("top_events_app.R").
rm(list=ls())
library(shiny)
library(shinydashboard)
library(dplyr)
library(tidyr)
library(ggplot2)
source("~/workshopdemo/functions.R")

ex_adae <- formatters::ex_adae
ex_advs <- formatters::ex_advs

# Populate the dropdown with parameter codes that have a visit and treatment arm.
param_choices <- ex_advs |>
  filter(!is.na(PARAMCD), !is.na(AVISITN), !is.na(AVISIT), !is.na(ARM)) |>
  distinct(PARAMCD) |>
  arrange(PARAMCD) |>
  pull(PARAMCD) |>
  as.character()


# 3. UI. dashboardPage() combines the header, sidebar, and body.
ui <- dashboardPage(
  header = dashboardHeader(title = "Events and vital signs"),
  
  # Both inputs are visible. Each one controls its own output.
  sidebar = dashboardSidebar(
    sliderInput("top_n", "Number of event terms",
                min = 1, max = 10, value = 8, step = 1),
    selectInput("paramcd", "Vital sign (PARAMCD)",
                choices = param_choices, selected = "DIABP")
  ),
  
  # A row spans 12 grid units. Two columns of width 6 share the page equally.
  body = dashboardBody(
    fluidRow(
      column(width = 6, plotOutput("event_plot", height = "650px")),
      column(width = 6,
             div(style = "overflow-x: auto;", gt::gt_output("visit_table")))
    )
  )
)

# 4. Server. Each output reads only the input that controls it.
server <- function(input, output) {
  
  output$event_plot <- renderPlot({
    plot_top_events(ex_adae, top_n = input$top_n)
  })
  
  output$visit_table <- gt::render_gt({
    req(input$paramcd)
    summary_by_visit(ex_advs, paramcd = input$paramcd)$table
  })
}

shinyApp(ui = ui, server = server)
