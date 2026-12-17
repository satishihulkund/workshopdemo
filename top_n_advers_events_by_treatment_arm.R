# What are the Top 3 most frequest adverse events regardless of treatment.
# What is distribution of events by treatment?

# step 1 : Run the code----
# step 2 : if any error occurs use traceback and indentify where the and when error occurs----
# Step 3 : fix the bug and the run code if no errors check the output if it is as expected----
# step 4 : if the output is not as expected user breakpoint strategy to see where the programming is not going as expected----
# step 5 : Make necessary changes----

rm(list = ls())
library(dplyr)
library(ggplot2)

plot_top_events<- function(data, top_n = 5) {
  
  adae <- data %>%
    filter(SAFFL=="Y",!is.na(AEDECOD)) 
  
  top_events <- adae %>%
    filter(!is.na(AEDECOD)) %>%
    count(AEDECOD, sort = TRUE, name = "total") %>%
    slice_head(n = 5)
  
  # add the necessary code for plotting the top events by arm
  arm_events<-
  
  
  dodge <- position_dodge(width = 0.8)
  
  ggplot(top_events, aes(x = AEDECOD, y = events)) +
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

plot_top_events(ex_adae,top_n=3)

