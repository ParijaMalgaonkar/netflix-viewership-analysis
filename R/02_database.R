# ==============================================================================
# Team 22 — Content Characteristics, Popularity, and Staying Power in
#           Netflix Viewership, 2023–2026
# File:     R/02_database.R
# Author:   Arina Serebryanik (Member B)
# Purpose:  Build the normalized SQLite database (netflix.db) from the shared
#           data files and check its keys.
# Inputs:   data/processed/netflix_long_v1.csv
#           data/processed/netflix_imdb_final_v1.csv
#           data/processed/title_genres_v1.csv
# Outputs:  netflix.db (project root; not on GitHub because of its size)
# Run after: 01_cleaning.R. Run from the project root.
# Packages: DBI, RSQLite, tidyverse
# Data version: v1        Last updated: 2026-12-09
# ==============================================================================

library(DBI)
library(RSQLite)
library(tidyverse)

# ---- 1. Load data ------------------------------------------------------------
f1 <- read_csv("data/processed/netflix_long_v1.csv",       show_col_types = FALSE)
f2 <- read_csv("data/processed/netflix_imdb_final_v1.csv", show_col_types = FALSE)
f3 <- read_csv("data/processed/title_genres_v1.csv",       show_col_types = FALSE)

# ---- 2. Create the schema ----------------------------------------------------
# WHY: one title appears in many periods and can have several genres, so the
#      data is split into four tables; title_genres is the bridge table for the
#      many-to-many title–genre relationship.
# [USED IN] Report: Sec 2.2 (database schema)
if (file.exists("netflix.db")) file.remove("netflix.db")
con <- dbConnect(SQLite(), "netflix.db")
dbExecute(con, "PRAGMA foreign_keys = ON")

dbExecute(con, "CREATE TABLE periods (
  period TEXT PRIMARY KEY, report_year INTEGER, report_half TEXT,
  period_start TEXT, period_end TEXT)")
dbExecute(con, "CREATE TABLE titles (
  title_key TEXT PRIMARY KEY, title_clean TEXT, raw_title TEXT, show_name TEXT,
  season_number INTEGER, is_limited_series INTEGER, content_type TEXT,
  runtime_min REAL, release_date TEXT, release_year INTEGER, is_original INTEGER,
  is_non_english INTEGER, imdb_tconst TEXT, imdb_match TEXT, genres TEXT)")
dbExecute(con, "CREATE TABLE engagement (
  title_key TEXT REFERENCES titles(title_key),
  period TEXT REFERENCES periods(period),
  hours_viewed REAL, views REAL, available_globally TEXT,
  PRIMARY KEY (title_key, period))")
dbExecute(con, "CREATE TABLE title_genres (
  title_key TEXT REFERENCES titles(title_key), genre TEXT,
  PRIMARY KEY (title_key, genre))")

# ---- 3. Fill the tables ------------------------------------------------------
periods_df <- f1 |>
  distinct(period, report_year, report_half, period_start, period_end) |>
  arrange(period) |>
  mutate(across(c(period_start, period_end), as.character))

titles_df <- f2 |>
  select(title_key, title_clean, raw_title, show_name, season_number,
         is_limited_series, content_type, runtime_min, release_date,
         release_year, is_original, is_non_english, imdb_tconst, imdb_match, genres) |>
  mutate(across(c(is_limited_series, is_original, is_non_english), as.integer),
         release_date = as.character(release_date))

engagement_df <- f1 |> select(title_key, period, hours_viewed, views, available_globally)

# NOTE: parent tables (periods, titles) are filled first because of the foreign keys.
dbAppendTable(con, "periods",      periods_df)
dbAppendTable(con, "titles",       titles_df)
dbAppendTable(con, "engagement",   engagement_df)
dbAppendTable(con, "title_genres", f3)

# WHY: RQ3 joins titles to itself on show_name; an index makes that join fast.
dbExecute(con, "CREATE INDEX idx_titles_show ON titles(show_name, season_number)")

# ---- 4. Checks ---------------------------------------------------------------
# [USED IN] Report: Sec 2.2 (32,337 titles, 115,932 engagement rows, no key violations)
print(dbGetQuery(con, "SELECT COUNT(*) AS n_titles FROM titles"))
print(dbGetQuery(con, "SELECT COUNT(*) AS n_engagement FROM engagement"))
fk_problems <- dbGetQuery(con, "PRAGMA foreign_key_check")
cat("Foreign-key violations:", nrow(fk_problems), "\n")
stopifnot(nrow(fk_problems) == 0)

dbDisconnect(con)
