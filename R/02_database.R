# 02_database.R | Member B | Build netflix.db from the four shared CSVs (v1)
# Run from the project folder. Set data_dir to the shared data folder.
library(DBI); library(RSQLite); library(tidyverse)

data_dir <- "data"   # <- change to your shared-folder path
f1 <- read_csv(file.path(data_dir, "netflix_long_v1.csv"),         show_col_types = FALSE)
f2 <- read_csv(file.path(data_dir, "netflix_imdb_final_v1.csv"),   show_col_types = FALSE)
f3 <- read_csv(file.path(data_dir, "title_genres_v1.csv"),         show_col_types = FALSE)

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

# Order matters because of foreign keys: periods and titles first
dbAppendTable(con, "periods",      periods_df)
dbAppendTable(con, "titles",       titles_df)
dbAppendTable(con, "engagement",   engagement_df)
dbAppendTable(con, "title_genres", f3)

# Sanity checks
print(dbGetQuery(con, "SELECT COUNT(*) AS n_titles FROM titles"))
print(dbGetQuery(con, "PRAGMA foreign_key_check"))   # should return 0 rows
dbDisconnect(con)
