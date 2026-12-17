rm(list = ls())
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


# User interface side----
header = dashboardHeader(title = "Events and vital signs")

sidebar = dashboardSidebar(
  sidebarMenu(
    id = "page",
    menuItem("Adverse events", tabName = "events", icon = icon("chart-bar"), selected = TRUE),
    menuItem("Vital signs table", tabName = "vitals", icon = icon("table"))
  ),
  uiOutput("sidebar_controls")
)

# dashboard body ----
body = dashboardBody(
  tabItems(
    tabItem(tabName = "events", plotOutput("event_plot", height = "650px")),
    tabItem(tabName = "vitals", gt::gt_output("visit_table"))
  )
)

ui <- dashboardPage(header,sidebar,body)


# Server side ----

server <- function(input, output) {
 
  
  output$sidebar_controls <- renderUI({
    
    req(input$page)
    
    if (input$page == "events") {
      sliderInput("top_n", "Number of event terms",min = 1, max = 10, value = 8, step = 1)
    } else if (input$page == "vitals") {
      selectInput("paramcd", "Vital sign (PARAMCD)",choices = param_choices, selected = "DIABP")
    }
  })
  
  output$event_plot <- renderPlot({
    req(input$top_n)
    plot_top_events(ex_adae, top_n = input$top_n)
  })
  
  output$visit_table <- gt::render_gt({
    req(input$paramcd)
    summary_by_visit(ex_advs, paramcd = input$paramcd)$table
  })
}

shinyApp(ui = ui, server = server)