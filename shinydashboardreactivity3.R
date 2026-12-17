# Adverse events and vital signs | One page with a shared treatment filter
# Install once: install.packages(c("shiny", "shinydashboard", "dplyr", "tidyr", "ggplot2", "formatters", "gt"))
# Stop any running app, then run shiny::runApp(file.choose(), launch.browser = TRUE)
# and select this script.
rm(list=ls())
library(shiny)
library(shinydashboard)
library(dplyr)
library(tidyr)
library(ggplot2)

source("~/workshopdemo/functions.R")

ex_adae <- formatters::ex_adae |>
  mutate(ACTARM = as.factor(ACTARM))

ex_advs <- formatters::ex_advs

# Match treatment labels across the actual arm in ADAE and the planned arm in ADVS.
treatment_choices <- sort(unique(c(as.character(ex_adae$ACTARM),
                                   as.character(ex_advs$ARM))))

# Populate the dropdown with parameter codes that have a visit and treatment arm.
param_choices <- ex_advs |>
  filter(!is.na(PARAMCD), !is.na(AVISITN), !is.na(AVISIT), !is.na(ARM)) |>
  distinct(PARAMCD) |>
  arrange(PARAMCD) |>
  pull(PARAMCD) |>
  as.character()

# Dashboard Header----
header = dashboardHeader(title = "Events and vital signs")

# Dashbaord sidebar----
sidebar = dashboardSidebar(
  
  sidebarMenu(
    menuItem("Adverse Events", tabName = "events", icon = icon("exclamation-triangle")),
    menuItem("Vital Signs",    tabName = "vitals", icon = icon("heartbeat"))
  ),
  
  checkboxGroupInput("treatments", "Treatment arms",
                     choices = treatment_choices, selected = treatment_choices),
  sliderInput("top_n", "Number of event terms",
              min = 1, max = 10, value = 8, step = 1),
  selectInput("paramcd", "Vital sign (PARAMCD)",
              choices = param_choices, selected = "DIABP")
)

# Dashboard Body ----
body <- dashboardBody(
  tabItems(
    tabItem(
      tabName = "events",
      plotOutput("event_plot", height = "650px")
    ),
    tabItem(
      tabName = "vitals",
      tabBox(
        title = "Vital Signs Analysis",
        width = 12,
        tabPanel(
          title = "Mean Plot",
          plotOutput("visit_plot", height = "550px")
        ),
        tabPanel(
          title = "Summary Table",
          gt::gt_output("visit_table")
        )
      )
    )
  )
)
# 3. UI. dashboardPage() combines the header, sidebar, and body----
ui <- dashboardPage(header,sidebar,body)

# 4. Server. Each output calls selected_treatments(), so either responds to a checkbox change.
server <- function(input, output) {
  
  
  selected_treatments <- reactive({
    validate(need(length(input$treatments) > 0L, "Select at least one treatment arm."))
    input$treatments
  })
  
  output$event_plot <- renderPlot({
    arms <- selected_treatments()
    events <- ex_adae |> filter(ACTARM %in% arms)
    validate(need(any(!is.na(events$AEDECOD)), "No adverse events for the selected arms."))
    plot_top_events(events, top_n = input$top_n)
  })
  
  visit_results <- reactive({
    req(input$paramcd)
    arms <- selected_treatments()
    vitals <- ex_advs |>
      filter(ARM %in% arms, !is.na(AVISITN), !is.na(AVISIT))
    validate(need(input$paramcd %in% vitals$PARAMCD,
                  "No visits for this parameter in the selected arms."))
    summary_by_visit(vitals, paramcd = input$paramcd)
  })
  
  output$visit_plot <- renderPlot({
    visit_results()$plot
  })
  
  output$visit_table <- gt::render_gt({
    visit_results()$table
  })
}

shinyApp(ui = ui, server = server)
