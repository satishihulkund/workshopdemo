# excercise  solutions

#1----
build_baseline_chart(advs,"DIABP")

#2----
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
  
param_label <- unique(stats_df$PARAM)[1]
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
  

  
  # 3. Create dot plot object
  dot_plot <- ggplot(stats_df, aes(x = mean, y = ARM)) +
    geom_point(size = 3.5, color = "navy") +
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

chart_vs <- build_baseline_charttable(advs, "SYSBP")
chart_vs$table
chart_vs$plot


#3-----
plot_top_events <- function(data, top_n = 5) {
  
  top_events <- data %>%
    filter(!is.na(AEDECOD)) %>%
    count(AEDECOD, name = "total") %>%
    arrange(desc(total))%>%
    slice_head(n = top_n)
  
  # Plotting from the data ----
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

plot_top_events(ex_adae,top_n=2)


plot_top_events_trt<- function(data, top_n = 5) {
  
  # Choose the same preferred terms for every arm using the overall event count.
  top_events <- data %>%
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
    scale_fill_brewer(palette = "Dark2") +
    coord_flip() +
    labs(title = paste("Top", nrow(top_events), "adverse events by treatment arm"),
         x = "Adverse event preferred term", y = "Number of events",
         fill = "Actual treatment arm") +
    theme_minimal(base_size = 12) +
    theme(legend.position = "bottom")
}

plot_top_events_trt(ex_adae,top_n=2)


