# ==============================================================================
# Team 22 — Content Characteristics, Popularity, and Staying Power in
#           Netflix Viewership, 2023–2026
# File:     R/01_cleaning.R
# Author:   Parija Malgaonkar (Member A, data lead)
# Purpose:  Turn the stacked, IMDb-matched Netflix file into the four shared
#           analysis files used by every other script.
# Inputs:   data/raw/netflix_titles_clean_long.csv  (7 reports stacked, titles
#                                                    parsed, IMDb IDs matched)
#           data/raw/title.basics.tsv.gz             (IMDb, downloaded 2026-10-28)
# Outputs:  data/processed/netflix_long_v1.csv       one row per title per period
#           data/processed/netflix_imdb_final_v1.csv one row per title, yearly totals
#           data/processed/title_genres_v1.csv       one row per title–genre pair
#           data/processed/genre_indicators_v1.csv   one row per title, 0/1 genres
# Run after: nothing (first script). Run from the project root.
# Packages: tidyverse
# Data version: v1        Last updated: 2026-12-09
# ==============================================================================
# NOTE: netflix_titles_clean_long.csv was produced before this script: it
#       stacks the TV and Film sheets of all seven reports, splits
#       "English // Original" titles and "Show: Season N" labels, and matches
#       titles to IMDb (cleaned English title, or show name for TV, among
#       entries of a compatible type; titles with more than one candidate are
#       left unmatched; imdb_match = unique / ambiguous / no match).

library(tidyverse)

dir.create("data/processed", showWarnings = FALSE, recursive = TRUE)

# ---- 1. Load data ------------------------------------------------------------
raw <- read_csv("data/raw/netflix_titles_clean_long.csv", show_col_types = FALSE)

imdb_genres <- read_tsv("data/raw/title.basics.tsv.gz",
                        na = "\\N", quote = "",          # WHY: IMDb codes missing as \N;
                        col_select = c(tconst, genres),  #      quote = "" stops titles with
                        show_col_types = FALSE)          #      quote marks breaking parsing

# ---- 2. Types, unique key, runtime ------------------------------------------
long <- raw %>%
  mutate(
    # WHY: the reports store counts as text like "1,600,000"
    hours_viewed = if (is.character(hours_viewed)) parse_number(hours_viewed) else hours_viewed,
    views        = if (is.character(views)) parse_number(views) else views,
    release_date = as.Date(release_date),
    # WHY: cleaned titles are not unique (705 titles share a cleaned name, e.g.
    #      two films called "100 Meters"), so the key adds the original title.
    title_key    = paste(title_clean, raw_title, sep = " | ")
  ) %>%
  group_by(title_key) %>%
  # WHY: the 2023 H1 report has no runtime column; a title's runtime is the
  #      same in every report, so copy it from the title's other reports.
  fill(runtime_min, .direction = "downup") %>%
  ungroup()

# Non-English indicator: Netflix lists non-English titles as "English // Original"
# NOTE: a non-English title listed without its original name would be missed.
if (!"is_non_english" %in% names(long)) {
  long <- long %>% mutate(is_non_english = str_detect(raw_title, "//"))
}

# ---- 3. Netflix originals ----------------------------------------------------
# WHY: Netflix lists a premiere date only for titles that premiered on Netflix,
#      so a date from the Netflix report marks an original. Dates taken from
#      IMDb (release_date_source = "IMDb start year") do not count.
# NOTE: a few exclusive licensed titles that premiered on Netflix may be included.
print(count(long, release_date_source))
long <- long %>%
  mutate(is_original = !is.na(release_date) & release_date_source == "Netflix report")

# ---- 4. Period dates and title age -------------------------------------------
long <- long %>%
  mutate(
    period_start = make_date(report_year, if_else(report_half == "H1", 1, 7), 1),
    period_end   = if_else(report_half == "H1",
                           make_date(report_year, 6, 30),
                           make_date(report_year, 12, 31)),
    # WHY: age is measured at the END of the period so titles released partway
    #      through a period never get a negative age.
    # NOTE: without a Netflix date we use the IMDb year + 0.5 (mid-year); for TV
    #       this is when the series started, not the season.
    title_age_years = if_else(!is.na(release_date),
                              as.numeric(period_end - release_date) / 365.25,
                              report_year - release_year + 0.5)
  )
print(summary(long$title_age_years))   # check: no negative ages

# ---- 5. Genres from IMDb -----------------------------------------------------
if (!"genres" %in% names(long)) {
  long <- long %>% left_join(imdb_genres, by = c("imdb_tconst" = "tconst"))
}

# ---- 6. File 1: long file (one row per title per period) ---------------------
# [USED IN] RQ2 (05), RQ3 (06), EDA (03), database (02)
netflix_long <- long %>%
  select(title_key, title_clean, raw_title, show_name, season_number,
         is_limited_series, content_type, period, report_year, report_half,
         period_start, period_end, hours_viewed, views, runtime_min,
         available_globally, release_date, release_year, title_age_years,
         is_original, is_non_english, imdb_tconst, any_of("imdb_match"), genres)

# ---- 7. File 2: wide file (one row per title, yearly totals) -----------------
# [USED IN] RQ1 (04), EDA (03), database (02)
titles <- netflix_long %>%
  arrange(title_key, period) %>%
  group_by(title_key) %>%
  summarise(
    across(c(title_clean, raw_title, show_name, season_number, is_limited_series,
             content_type, runtime_min, release_date, release_year,
             is_original, is_non_english, imdb_tconst, any_of("imdb_match"), genres),
           ~ first(na.omit(.x))),
    available_globally = last(na.omit(available_globally)),   # most recent value
    .groups = "drop"
  )

yearly <- netflix_long %>%
  group_by(title_key, report_year) %>%
  summarise(
    hours        = sum(hours_viewed, na.rm = TRUE),
    # WHY: keep 2023 H1's missing views as NA, not 0
    views        = if (all(is.na(views))) NA_real_ else sum(views, na.rm = TRUE),
    # WHY: a title in only one half-year report has about half a year of views;
    #      RQ1 uses this count as a control.
    n_reports    = n(),
    avail_global = if_else(any(available_globally == "Yes", na.rm = TRUE), "Yes", "No"),
    .groups = "drop"
  ) %>%
  pivot_wider(id_cols = title_key, names_from = report_year,
              values_from = c(hours, views, n_reports, avail_global))

netflix_wide <- titles %>% left_join(yearly, by = "title_key")

# NOTE: a missing hours_/views_ value means the title was below 50,000 hours or
#       not on Netflix that year. It is never zero viewing.

# ---- 8. Files 3 and 4: genre table and genre indicators ----------------------
print(titles %>% filter(!is.na(genres)) %>% separate_rows(genres, sep = ",") %>%
        count(genres, sort = TRUE), n = 40)

# WHY: genres with fewer than 30 titles would give unstable estimates, so they
#      are grouped as "Other". IMDb lists genres alphabetically, so no genre is
#      treated as the "main" one.
title_genres <- titles %>%
  filter(!is.na(genres)) %>%
  select(title_key, genre = genres) %>%
  separate_rows(genre, sep = ",") %>%
  mutate(genre = as.character(fct_lump_min(genre, min = 30, other_level = "Other"))) %>%
  distinct()

# WHY: titles have up to three genres, so one 0/1 column per genre (not a single
#      genre column). Hyphens become underscores so names work in formulas.
genre_indicators <- title_genres %>%
  mutate(value = 1L) %>%
  pivot_wider(names_from = genre, values_from = value,
              values_fill = 0, names_prefix = "genre_") %>%
  rename_with(~ str_replace_all(.x, "-", "_"))

# ---- 9. Validation checks (the script stops if any fails) --------------------
stopifnot(!any(duplicated(netflix_wide$title_key)))                     # one row per title
stopifnot(!any(duplicated(netflix_long[c("title_key", "period")])))      # one row per title-period
stopifnot(nrow(netflix_wide) == n_distinct(netflix_long$title_key))     # same titles in both
stopifnot(isTRUE(all.equal(                                             # same total hours
  sum(netflix_long$hours_viewed, na.rm = TRUE),
  sum(select(netflix_wide, starts_with("hours_")), na.rm = TRUE))))
stopifnot(nrow(genre_indicators) == n_distinct(title_genres$title_key)) # one indicator row per title

cat("Titles:", nrow(netflix_wide), " Title-period rows:", nrow(netflix_long), "\n")

# ---- 10. Known data issues (documented, not changed) -------------------------
# NOTE: none of these affects any result. Arina excluded the 208 shows from RQ3,
#       no bad season number is in the RQ3 sample, and RQ1/RQ2 don't use season.
dup_s1 <- netflix_wide %>% filter(season_number == 1) %>% count(show_name) %>% filter(n > 1)
cat("Show names with more than one Season 1 title:", nrow(dup_s1), "\n")
cat("Season numbers above 50 (years recorded as seasons):",
    sum(netflix_wide$season_number > 50, na.rm = TRUE), "\n")
cat("IMDb-matched titles with no genre:",
    sum(!is.na(netflix_wide$imdb_tconst) & is.na(netflix_wide$genres)), "\n")

# ---- 11. Save the four shared files ------------------------------------------
write_csv(netflix_long,     "data/processed/netflix_long_v1.csv")
write_csv(netflix_wide,     "data/processed/netflix_imdb_final_v1.csv")
write_csv(title_genres,     "data/processed/title_genres_v1.csv")
write_csv(genre_indicators, "data/processed/genre_indicators_v1.csv")
cat("Saved four files to data/processed/\n")
