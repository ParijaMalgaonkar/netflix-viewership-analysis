# ==============================================================================
# Team 22 — Content Characteristics, Popularity, and Staying Power in
#           Netflix Viewership, 2023–2026
# File:     R/01b_data_summary.R
# Author:   Parija Malgaonkar (Member A, data lead)
# Purpose:  Compute every dataset-level number quoted in the proposal, slides,
#           and report (Table 1, slide 2 stat cards, Section 2.2).
# Inputs:   data/processed/netflix_long_v1.csv
#           data/processed/netflix_imdb_final_v1.csv
#           data/processed/genre_indicators_v1.csv
# Outputs:  output/report_table1_data_summary.csv
# Run after: 01_cleaning.R. Run from the project root.
# Packages: tidyverse
# Data version: v1        Last updated: 2026-12-09
# ==============================================================================

library(tidyverse)
dir.create("output", showWarnings = FALSE)

# ---- 1. Load data ------------------------------------------------------------
long   <- read_csv("data/processed/netflix_long_v1.csv",       show_col_types = FALSE)
wide   <- read_csv("data/processed/netflix_imdb_final_v1.csv", show_col_types = FALSE)
gind   <- read_csv("data/processed/genre_indicators_v1.csv",   show_col_types = FALSE)

pct <- function(x) round(100 * mean(x, na.rm = TRUE), 1)

# ---- 2. Counts ---------------------------------------------------------------
# [USED IN] Report: Abstract, Table 1 | Slides: slide 2 stat cards | Proposal: Summary
n_periods  <- n_distinct(long$period)
n_titles   <- nrow(wide)
type_count <- count(wide, content_type)
n_rows     <- nrow(long)
periods_per_title <- long %>% count(title_key)
n_all7  <- sum(periods_per_title$n == 7)
n_only1 <- sum(periods_per_title$n == 1)
print(type_count)

# [USED IN] Report: Sec 2.2 ("705 titles share a cleaned name")
n_shared_name <- sum(duplicated(wide$title_clean) | duplicated(wide$title_clean, fromLast = TRUE))

# ---- 3. Language and IMDb matching -------------------------------------------
# [USED IN] Report: Table 1, Discussion | Slides: slide 2, slide 6 limitations | Proposal: Plan
pct_non_english <- pct(wide$is_non_english)
unmatched       <- is.na(wide$imdb_tconst)
pct_unmatched   <- pct(unmatched)
pct_unm_tv      <- pct(unmatched[wide$content_type == "TV"])
pct_unm_film    <- pct(unmatched[wide$content_type == "Film"])
pct_unm_nonen   <- pct(unmatched[wide$is_non_english])
pct_unm_en      <- pct(unmatched[!wide$is_non_english])
if ("imdb_match" %in% names(wide)) print(count(wide, imdb_match))

# ---- 4. Hours per period and validation against Netflix ----------------------
# [USED IN] Report: Table 1, Sec 2.2 (96.8B vs. Netflix's ~97B)
hours_by_period <- long %>% group_by(period) %>%
  summarise(hours_billion = sum(hours_viewed, na.rm = TRUE) / 1e9, .groups = "drop")
print(hours_by_period)

# [USED IN] Report: Sec 2.2 (26 genre indicators)
n_genre_ind <- ncol(gind) - 1

# ---- 5. Print and save -------------------------------------------------------
table1 <- tribble(
  ~item, ~value,
  "Reporting periods", as.character(n_periods),
  "Unique titles", format(n_titles, big.mark = ","),
  "Films / TV seasons / unknown",
  paste(format(type_count$n[match(c("Film", "TV", "Unknown"), type_count$content_type)],
               big.mark = ","), collapse = " / "),
  "Title-period observations", format(n_rows, big.mark = ","),
  "Titles in all 7 periods / only 1", paste(n_all7, n_only1, sep = " / "),
  "Titles sharing a cleaned name", as.character(n_shared_name),
  "Non-English titles (%)", as.character(pct_non_english),
  "No IMDb match (%): all / TV / film", paste(pct_unmatched, pct_unm_tv, pct_unm_film, sep = " / "),
  "No IMDb match (%): non-English / English", paste(pct_unm_nonen, pct_unm_en, sep = " / "),
  "Hours per half-year (billion): min – max",
  paste(round(min(hours_by_period$hours_billion), 1), round(max(hours_by_period$hours_billion), 1), sep = " – "),
  "Genre indicators", as.character(n_genre_ind)
)
print(table1, n = Inf)
write_csv(table1, "output/report_table1_data_summary.csv")
