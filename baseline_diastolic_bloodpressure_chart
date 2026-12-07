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
library(dplyr)
advs <- formatters::ex_advs

# The selector accepts a short ADaM parameter code. A table with no matching
# records would be misleading, so it stops before any statistics are computed.
select_baseline <- function(data, code) {
  rows <- filter(data, ITTFL == "Y", AVISITN == 0, PARAMCD == .env$code)
  if (nrow(rows) == 0L) {
    stop("No baseline records matched the requested parameter.")
  }
  rows
}

build_baseline_table <- function(data) {
  rows <- select_baseline(data, "Diastolic Blood Pressure")
  
  # n counts measured records. Mean and SD use the same observed AVALs.
  rows %>%
    group_by(ARM) %>%
    summarise(
      n = sum(!is.na(AVAL)),
      mean_dbp = mean(AVAL, na.rm = TRUE),
      sd_dbp = sd(AVAL, na.rm = TRUE),
      .groups = "drop"
    )
}

# 2. Reproduce the failure and read the call stack ---------------------------
# Run this line by itself. Let the error return you to the console prompt.
dbp_table <- build_baseline_table(advs)

# Run this as your NEXT command. traceback() shows the calls active when
# the last uncaught error occurred. A new uncaught error replaces that trace.
traceback()

# Read from the bottom up to follow the order of calls. Find the report
# function, the helper it called, and stop() at the top. The numbering and
# file/line annotations can vary with your R session.
#   1. Which function raised the error?
#   2. What argument did the report pass to that function?
#   3. Which column does the helper compare that argument with?
#
# Run the failing call directly in the console for this exercise. Wrapping
# it in try() or tryCatch() catches the error and leaves the old trace in place.

# 3. Investigate and make a one-line repair ----------------------------------
# Inspect the real label/code pairs. Which entry is the helper expecting?
distinct(advs, PARAM, PARAMCD)

# Edit one argument in build_baseline_table(). Run its entire definition
# again so R picks up your edit. Then run the next two lines.
dbp_table <- build_baseline_table(advs)
print(dbp_table)

# 4. Verify the table and plot the means -------------------------------------
# Spot-check the Drug X row directly against the measured baseline values.
# Using the full parameter label gives us a second route to the source rows.
drug_x <- subset(advs, ITTFL == "Y" & AVISITN == 0 & ARM == "A: Drug X" &
                   PARAM == "Diastolic Blood Pressure" & !is.na(AVAL))
reported <- subset(dbp_table, ARM == "A: Drug X")

stopifnot(
  nrow(reported) == 1L, nrow(drug_x) > 1L,
  reported$n == nrow(drug_x),
  isTRUE(all.equal(reported$mean_dbp, mean(drug_x$AVAL))),
  isTRUE(all.equal(reported$sd_dbp, sd(drug_x$AVAL)))
)
message("QC passed: Drug X count, mean and SD agree with the source records.")

# Each dot is the mean of the observed baseline values for one arm.
dotchart(dbp_table$mean_dbp, labels = as.character(dbp_table$ARM),
         pch = 19, color = "navy",
         xlab = "Mean diastolic blood pressure (mmHg)",
         main = "Baseline diastolic blood pressure by treatment arm")

# Facilitator key | Read after attempting the exercise -----------------------
# 1. At the bottom of the traceback, find build_baseline_table(advs).
# 2. One level up, find select_baseline(data, "Diastolic Blood Pressure").
#    The helper raised the error, but the argument came from its caller.
# 3. The data show that "Diastolic Blood Pressure" is a PARAM label.
#    Its PARAMCD is "DIABP". Comparing the label with PARAMCD selects zero rows.
# 4. In build_baseline_table(), replace the assignment to rows with:
#      rows <- select_baseline(data, "DIABP")
# 5. Re-run that function definition, then the table call and section 4.
#    Success means one table row and one plotted mean per arm, plus a QC pass.
