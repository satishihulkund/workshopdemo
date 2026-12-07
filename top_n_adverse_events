# This code produces the plot for top n adversevents
# Top adverse events by actual treatment arm.
# Each ADAE row counts as one event, including repeats for the same participant.
# Run the script in RStudio. Change top_n in the last line to show more terms.

library(dplyr)
library(ggplot2)

plot_top_events <- function(data, top_n = 5) {
  # Choose the same preferred terms for every arm using the overall event count.
  
  num_event_to_plot<-5
  
  top_events <- data %>%
    filter(!is.na(AEDECOD)) %>%
    count(AEDECOD, sort = TRUE, name = "total") %>%
    slice_head(n = num_event_to_plot)
  
  # Count event records for each term and actual treatment arm.
  # .drop = FALSE keeps zero counts for absent combinations of factor levels.
  arm_events <- data %>%
    count(AEDECOD, ACTARM, name = "events", .drop = FALSE) %>%
    semi_join(top_events, by = "AEDECOD")
  
  # To practice, uncomment browser() and source the script.
  # Type arm_events to inspect the counts. For the first term in top_events,
  # predict which arm has the longest bar. Type c to display the plot.
  # browser()
  
  dodge <- position_dodge(width = 0.8)
  ggplot(arm_events, aes(x = AEDECOD, y = events, fill = ACTARM)) +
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

plot_top_events(ex_adae,8)

# Produce the plot for 
