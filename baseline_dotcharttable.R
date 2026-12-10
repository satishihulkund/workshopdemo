# step 1 : Run the code----
# step 2 : if any error occurs use traceback and indentify where the and when error occurs----
# Step 3 : fix the bug and the run code if no errors check the output if it is as expected----
# step 4 : if the output is not as expected user browser() function to see where the programming is not going as expected----
# step 5 : Make necessary changes----


# load libraries and required function 
library(dplyr)
library(ggplot2)
library(rtables)
library(gt)
source("~/workshopdemo/functions.R")

# Writing function which return chart and table for baseline measurements
build_baseline_charttable <- function(data, parameter) {
  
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
  
  # 2. Format display table (keeping ARM so rows are identifiable)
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

  param_label <- unique(stats_df$PARAM)[1]
  
  # 3. Create dot plot object
  dot_plot <- ggplot(summary_table, aes(x = mean, y = ARM)) +
    geom_point(size = 3.5, color = "navy") 
    labs(
      title = paste0("Baseline ", param_label, " by treatment arm"),
      x     = paste0("Mean ", param_label),
      y     = "Planned Treatment Arm"
    ) +
    theme_minimal()
  
  # 4. Return both outputs as a named list
  list(
    table = summary_table,
    plot  = dot_plot
  )
}

# Run and inspect outputs
chart_vs <- build_baseline_charttable(advs, "SYSBP")
