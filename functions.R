library(dplyr)
library(rlang)

plot_top_events <- function(data, top_n = 5) {
  # Choose the same preferred terms for every arm using the overall event count.
  top_events <- data %>%
    filter(!is.na(AEDECOD)) %>%
    count(AEDECOD, sort = TRUE, name = "total") %>%
    slice_head(n = top_n)
  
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

summary_by_visit <- function(data, paramcd) {
  
  # Filter to the selected parameter and non-missing records
  df <- data |>
    filter(PARAMCD == paramcd, !is.na(AVISITN), !is.na(AVISIT), !is.na(ARM), !is.na(AVAL))
  
  PARAM<-df%>%distinct(PARAM)%>%pull()
  
  # Summarise numeric stats once
  stats <- df |>
    group_by(AVISITN, AVISIT,ARM) |>
    summarise(
      n_val    = n(),
      mean_val = mean(AVAL),
      sd_val   = sd(AVAL),
      n           = as.character(n()),
      `Mean (SD)` = sprintf("%.2f (%.2f)", mean(AVAL), sd(AVAL)),
      Median      = sprintf("%.2f", median(AVAL)),
      `Min, Max`  = sprintf("%.2f, %.2f", min(AVAL), max(AVAL)),
      .groups = "drop"
    ) |>
    arrange(AVISITN, ARM)
  
  # 1. Clinical-style table: Statistics as rows, Treatment Arms as columns
  tbl <- stats |>
    select(AVISITN, AVISIT, ARM, n, `Mean (SD)`, Median, `Min, Max`) |>
    pivot_longer(
      cols = c(n, `Mean (SD)`, Median, `Min, Max`),
      names_to = "Statistic",
      values_to = "Value"
    ) |>
    pivot_wider(names_from = ARM, values_from = Value, values_fill = "-") |>
    arrange(AVISITN) |>
    select(-AVISITN) |>
    gt::gt(groupname_col = "AVISIT", rowname_col = "Statistic") |>
    gt::tab_header(title = paste(PARAM, "by Visit and Treatment Arm")) |>
    gt::tab_source_note("n = observed records. SD = sample standard deviation.")
  
  # 2. Mean by Visit Plot
  plot_df <- stats |>
    mutate(AVISIT = factor(AVISIT, levels = unique(AVISIT)))
  
  plt <- ggplot(plot_df, aes(x = AVISIT, y = mean_val, color = ARM, group = ARM)) +
    geom_line() +
    geom_point(size = 2.5) +
    labs(
      title = paste("Mean", PARAM, "by Visit"),
      x = "Visit",
      y = paste("Mean", PARAM),
      color = "Arm"
    ) +
    theme_minimal()
  
  list(table = tbl, plot = plt)
}
select_baseline <- function(data, code) {
  rows <- filter(data, ITTFL == "Y", AVISITN == 0, PARAMCD == .env$code)
  if (nrow(rows) == 0L) {
    stop("No baseline records matched the requested parameter.")
  }
  rows
}
