
# excercise  solutions

#Excercise 1----
#Using trace back inspect code. 
#Check distinct param,paramcd in input dataset passs the correct the correct input


build_baseline_chart(advs,"DIABP")

#Excercise 2----
# move the param_label before summary table is being created
# Instead of summary_table use the stats_df dataset in the ggplot
#
rm(list=ls())
library(dplyr)
library(ggplot2)
library(rtables)
library(gt)
source("~/workshopdemo/functions.R")

# Writing function which return chart and table for baseline measurements
build_baseline_tableplot <- function(data, parameter) {
  
  rows <- select_baseline(data, code = parameter)
  
  # 1. Compute numeric summary statistics (retaining ARM and PARAM for plotting)
  stats_df <- rows %>%
    group_by(ARM, PARAM, PARAMCD) %>%
    summarise(
      n      = sum(!is.na(AVAL)),
      mean   = mean(AVAL, na.rm = TRUE),
      sd     = sd(AVAL, na.rm = TRUE),
      median = median(AVAL, na.rm = TRUE),
      min    = min(AVAL, na.rm = TRUE),
      max    = max(AVAL, na.rm = TRUE),
      .groups = "drop"
    )
  
  param_label <- unique(stats_df$PARAM)[1]
  
  summary_table <- stats_df %>%
    transmute(
      `Treatment Arm`          = ARM,
      `Number of participants` = as.character(n),
      `Mean (SD)`              = sprintf("%.2f (%.2f)", mean, sd),
      Median                   = sprintf("%.2f", median),
      Range                    = sprintf("%.1f; %.2f", min, max)
    )%>%
    gt()%>%
    tab_header(
      title    = paste("Baseline", param_label),
      subtitle = "Intention-to-Treat Population"
    )
  
  plot <- ggplot(stats_df, aes(x = ARM, y = mean)) +
    geom_errorbar(
      aes(ymin = mean - sd, ymax = mean + sd),
      width = 0.2,
      color = "navy",
      linewidth = 0.8
    ) +
    geom_point(size = 3, color = "navy") +
    labs(
      title = paste("Baseline", param_label, "by Treatment Arm"),
      subtitle = "Error bars represent Mean ± SD",
      x = "Treatment Arm",
      y = paste("Mean", param_label)
    ) +
    theme_minimal()
  # 4. Return both outputs as a named list
  list(
    table = summary_table,
    plot  = plot
  )
}

# Run and inspect outputs
chart_vs <- build_baseline_tableplot(ex_advs, "DIABP")
chart_vs$table
chart_vs$plot

#Excercise 3-----
#remove pipe opertaor from first block
# use top_n in slide head
# Use top_events in the ggplot 
# specify y aesthtic inside aes() 
rm(list = ls())
library(dplyr)
library(ggplot2)
library(rtables)

plot_top_events <- function(data, top_n) {
  
  adae <- data %>%
    filter(SAFFL=="Y",!is.na(AEDECOD))
    
    top_events<-adae%>%
      select(USUBJID,AEDECOD,AETERM)%>%
      count(AEDECOD, name = "total") %>%
      slice_head(n = top_n)%>%
      arrange(desc(total))
    
    dodge <- position_dodge(width = 0.8)
    
    ggplot(top_events , aes(x=AEDECOD,y=total)) +
      geom_col(position = dodge, width = 0.72) +
      geom_text(aes(label = total), position = dodge, hjust = -0.2, size = 3.5) +
      scale_x_discrete(limits = rev(as.character(top_events$AEDECOD))) +
      scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
      scale_fill_brewer(palette = "Dark2") +
      coord_flip() +
      labs(title = paste("Top", nrow(top_events), "adverse events"),
           x = "Adverse event preferred term", y = "Number of events") +
      theme_minimal(base_size = 12) +
      theme(legend.position = "bottom")
}

plot_top_events(ex_adae,top_n=6)

# Excercise 4----
plot_top_events_trt<- function(data, top_n) {
  
  adae <- data %>%
    filter(SAFFL=="Y",!is.na(AEDECOD)) 
  
  top_events <- adae %>%
    filter(!is.na(AEDECOD)) %>%
    count(AEDECOD, sort = TRUE, name = "total") %>%
    slice_head(n = top_n)
  
  # add the necessary code for plotting the top events by arm
  arm_events <- data %>%
    count(AEDECOD, ACTARM, name = "events", .drop = FALSE) %>%
    semi_join(top_events, by = "AEDECOD")%>%arrange(desc(events))%>%
    group_by(AEDECOD)%>%mutate(tot=sum(events))%>%
    arrange(desc(tot))
  
  
  dodge <- position_dodge(width = 0.8)
  
  ggplot(arm_events, aes(x = AEDECOD, y = events,fill=ACTARM)) +
    geom_col(position = dodge, width = 0.72) +
    geom_text(aes(label = events), position = dodge, hjust = -0.2, size = 3.5) +
    scale_x_discrete(limits = rev(as.character(top_events$AEDECOD))) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
    # scale_fill_brewer(palette = "Dark2") +
    coord_flip() +
    labs(title = paste("Top", nrow(top_events), "adverse events by treatment arm"),
         x = "Adverse event preferred term", y = "Number of events",
         fill = "Actual treatment arm") +
    theme_minimal(base_size = 12) +
    theme(legend.position = "bottom")
}

plot_top_events_trt(ex_adae,top_n=6)


