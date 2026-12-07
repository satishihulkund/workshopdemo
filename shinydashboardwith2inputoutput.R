library(shiny)
library(shinydashboard)
library(dplyr)
library(gtsummary)

source("~/workshopdemo/functions.R")

param_choices <- ex_advs |>
  filter(!is.na(PARAMCD), !is.na(AVISITN), !is.na(AVISIT), !is.na(ARM)) |>
  distinct(PARAMCD) |>
  arrange(PARAMCD) |>
  pull(PARAMCD) |>
  as.character()

ui <- dashboardPage(
  header = dashboardHeader(title = "Events and vital signs"),
  
  # The slider controls the adverse-event plot. The dropdown controls the table.
  sidebar = dashboardSidebar(
    sliderInput("top_n", "Number of event terms",
                min = 1, max = 10, value = 8, step = 1),
    selectInput("paramcd", "Vital sign (PARAMCD)",
                choices = param_choices, selected = "DIABP")
  ),
  
  body = dashboardBody(
    plotOutput("event_plot", height = "650px"),
    gt::gt_output("visit_table")
  )
)

# 4. Server. Each output reads only the input that controls it.
server <- function(input, output) {
  output$event_plot <- renderPlot({
    plot_top_events(ex_adae, top_n = input$top_n)
  })
  
  output$visit_table <- gt::render_gt({
    req(input$paramcd)
    summary_by_visit(ex_advs, paramcd = input$paramcd)
  })
}

shinyApp(ui = ui, server = server)
