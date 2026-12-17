# Adverse events, vital signs, and ADSL demographics | Shared treatment filter
# Install once: install.packages(c("shiny", "shinydashboard", "dplyr", "tidyr", "ggplot2", "formatters", "gt"))
rm(list = ls())
library(shiny)
library(shinydashboard)
library(dplyr)
library(tidyr)
library(ggplot2)

ex_adae <- formatters::ex_adae |>
  mutate(ACTARM = as.factor(ACTARM))

ex_advs <- formatters::ex_advs
ex_adsl <- formatters::ex_adsl

# Match treatment labels across ADAE (ACTARM), ADVS (ARM), and ADSL (ARM).
treatment_choices <- sort(unique(c(
  as.character(ex_adae$ACTARM),
  as.character(ex_advs$ARM),
  as.character(ex_adsl$ARM)
)))

# Populate the vital sign dropdown.
param_choices <- ex_advs |>
  filter(!is.na(PARAMCD), !is.na(AVISITN), !is.na(AVISIT), !is.na(ARM)) |>
  distinct(PARAMCD) |>
  arrange(PARAMCD) |>
  pull(PARAMCD) |>
  as.character()

# Identify continuous and categorical variables in ADSL for the third tab.
cont_choices <- ex_adsl |>
  select(where(is.numeric)) |>
  names()

cat_choices <- ex_adsl |>
  select(where(~ is.factor(.) || is.character(.))) |>
  select(-any_of(c("USUBJID", "SUBJID", "STUDYID", "SITEID", "ARM", "ACTARM"))) |>
  names()

# Dashboard Header ----
header <- dashboardHeader(title = "Events and vital signs")

# Dashboard Sidebar ----
sidebar <- dashboardSidebar(
  sidebarMenu(
    menuItem("Adverse Events", tabName = "events", icon = icon("exclamation-triangle")),
    menuItem("Vital Signs",    tabName = "vitals", icon = icon("heartbeat")),
    menuItem("Demographics",   tabName = "adsl",   icon = icon("users"))
  ),

  checkboxGroupInput("treatments", "Treatment arms",
                     choices = treatment_choices, selected = treatment_choices),
  
  actionButton("apply_btn", "Apply Treatment Filter", icon = icon("refresh")),
  
  sliderInput("top_n", "Number of event terms",
              min = 1, max = 10, value = 8, step = 1),
  selectInput("paramcd", "Vital sign (PARAMCD)",
              choices = param_choices, selected = "DIABP"),
  selectInput("cont_var", "ADSL Continuous variable",
              choices = cont_choices, selected = "AGE"),
  selectInput("cat_var", "ADSL Categorical variable",
              choices = cat_choices, selected = "SEX")
)

# Dashboard Body ----
body <- dashboardBody(
  tabItems(
    tabItem(tabName = "events", plotOutput("event_plot", height = "650px")),
    tabItem(tabName = "vitals", gt::gt_output("visit_table")),
    tabItem(
      tabName = "adsl",
      fluidRow(
        column(width = 6, plotOutput("adsl_hist", height = "550px")),
        column(width = 6, plotOutput("adsl_bar",  height = "550px"))
      )
    )
  )
)

# UI ----
ui <- dashboardPage(header, sidebar, body)

# Server ----
server <- function(input, output) {
  
  selected_treatments <- eventReactive(input$apply_btn, {
    validate(need(length(input$treatments) > 0L, "Select at least one treatment arm."))
    input$treatments
  }, ignoreNULL = FALSE)
  
  output$event_plot <- renderPlot({
    arms <- selected_treatments()
    events <- ex_adae |> filter(ACTARM %in% arms)
    validate(need(any(!is.na(events$AEDECOD)), "No adverse events for the selected arms."))
    plot_top_events(events, top_n = input$top_n)
  })
  
  output$visit_table <- gt::render_gt({
    req(input$paramcd)
    arms <- selected_treatments()
    vitals <- ex_advs |>
      filter(ARM %in% arms, !is.na(AVISITN), !is.na(AVISIT))
    validate(need(input$paramcd %in% vitals$PARAMCD,
                  "No visits for this parameter in the selected arms."))
    summary_by_visit(vitals, paramcd = input$paramcd)
  })
  
  output$adsl_hist <- renderPlot({
    req(input$cont_var)
    arms <- selected_treatments()
    df <- ex_adsl |> filter(ARM %in% arms, !is.na(.data[[input$cont_var]]))
    validate(need(nrow(df) > 0L, "No data for the selected arms."))
    
    ggplot(df, aes(x = .data[[input$cont_var]], fill = ARM)) +
      geom_histogram(bins = 20, alpha = 0.7, position = "identity", color = "white") +
      facet_wrap(~ ARM, ncol = 1) +
      labs(
        title = paste("Distribution of", input$cont_var, "by Treatment Arm"),
        x = input$cont_var,
        y = "Count"
      ) +
      theme_minimal() +
      theme(legend.position = "none")
  })
  
  output$adsl_bar <- renderPlot({
    req(input$cat_var)
    arms <- selected_treatments()
    df <- ex_adsl |> filter(ARM %in% arms, !is.na(.data[[input$cat_var]]))
    validate(need(nrow(df) > 0L, "No data for the selected arms."))
    
    ggplot(df, aes(x = .data[[input$cat_var]], fill = ARM)) +
      geom_bar(position = "dodge") +
      labs(
        title = paste(input$cat_var, "Counts by Treatment Arm"),
        x = input$cat_var,
        y = "Count",
        fill = "Treatment Arm"
      ) +
      theme_minimal()
  })
}

shinyApp(ui = ui, server = server)