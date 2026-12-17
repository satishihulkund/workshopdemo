# Step 1 : Run the below lines of code in the program----
# Step 2 : If any error occurs use traceback to identify where and when the error occurs----
# Step 3 : fix the bug and run the code again----
# Step 4 : produce a dot chart

rm(list=ls())
library(dplyr)
library(rtables)
library(tidyverse)

# loading required function
source("~/workshopdemo/functions.R")

advs<-ex_advs

build_baseline_chart <- function(data, parameter) {
  
  rows <- select_baseline(data, code = parameter)
  
  # n counts measured records. Mean and SD use the same observed AVALs.
  df <- rows %>%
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
  
  param_label <- unique(df$PARAM)
  
  p <- ggplot(df, aes(x = ARM, y = mean)) +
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
  
  return(p)
}

chart_vs <- build_baseline_chart(advs, "Diastolic Blood pressure")

 
 
