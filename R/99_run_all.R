# ==============================================================================
# Team 22 — Content Characteristics, Popularity, and Staying Power in
#           Netflix Viewership, 2023–2026
# File:     R/99_run_all.R
# Author:   Parija Malgaonkar (Member A)
# Purpose:  Rebuild every data file, number, table, and figure in order.
# Run:      open netflix-viewership-analysis.Rproj, then source("R/99_run_all.R")
# Needs:    data/raw/netflix_titles_clean_long.csv and data/raw/title.basics.tsv.gz
# ==============================================================================

scripts <- c(
  "R/00_theme.R",              # Shun: shared plot theme
  "R/01_cleaning.R",           # Parija: four processed data files
  "R/01b_data_summary.R",      # Parija: dataset numbers (Table 1)
  "R/02_database.R",           # Arina: SQLite database and data checks
  "R/03_eda.R",                # Shun: exploratory figures
  "R/04_rq1_model.R",          # Shantanu: RQ1 regression
  "R/05_rq2_staying_power.R",  # Henry: RQ2 staying power
  "R/06_rq3_retention.R"       # Arina: RQ3 season retention
)

for (s in scripts) {
  if (!file.exists(s)) { message("MISSING: ", s); next }
  message("\n==== Running ", s, " ====")
  source(s, local = new.env())   # each script runs in its own environment
}

dir.create("output", showWarnings = FALSE)
writeLines(capture.output(sessionInfo()), "output/sessionInfo.txt")
message("\nDone. R and package versions saved to output/sessionInfo.txt")
