# Hands-on R exercise | Follow a failed vital-signs table with traceback()
# Time: about 5 minutes. Use an interactive R or RStudio console.
# Deliverable: a table and a dot plot of baseline diastolic blood pressure
# for the intention-to-treat population, by planned treatment arm.
#
# Run section 1 first. In section 2, send each command to the console
# separately (Ctrl+Enter or Cmd+Enter). Running the entire file with Source
# stops at the intentional error before you reach the investigation.

# 1. Load the example data and define the report -----------------------------
# One-time setup, if needed: install.packages(c("formatters", "dplyr"))
rm(list=ls())
library(dplyr)

source("~/workshopdemo/functions.R")

advs <- formatters::ex_advs


build_baseline_chart <- function(data,parameter) {

  rows <- select_baseline(data, code=parameter)
  
  # n counts measured records. Mean and SD use the same observed AVALs.
  df<-rows %>%
    group_by(ARM,PARAM,PARAMCD) 
    summarise(
      n = sum(!is.na(AVAL)),
      mean = mean(AVAL, na.rm = TRUE),
      sd = sd(AVAL, na.rm = TRUE),
      .groups = "drop"
    )
  
  dotchart(df$mean, 
           labels = as.character(unique(df$ARM)),
           pch = 19, color = "navy",
           xlab = paste0("Mean",df$PARAM),
           main = paste0("Baseline",unique(df$PARAM),"by treatment arm"))
}


dbp_table <- build_baseline_chart(advs,"Diastolic blood pressure")

# Run this as your NEXT command. traceback() shows the calls active when
# the last uncaught error occurred. A new uncaught error replaces that trace.
traceback()

 
 