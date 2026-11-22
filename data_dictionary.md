# Data Dictionary

Project: Content Characteristics, Popularity, and Staying Power in Netflix Viewership, 2023–2026
**Do not edit the CSV files by hand.**

## Sources

1. **Netflix, *What We Watched: A Netflix Engagement Report*** — seven half-year reports (2023 H1 through 2026 H1), downloaded as Excel files from Netflix's newsroom. Each report lists titles watched for more than 50,000 hours in that period.
2. **IMDb Non-Commercial Datasets, `title.basics.tsv.gz`** — https://developer.imdb.com/non-commercial-datasets/ (downloaded [FILL: download date]). Used for genres and release year.

## Quick facts (v1)

| Item | Value |
|---|---|
| Rows in `netflix_long` (title × period) | 115932 |
| Unique titles (films + TV seasons) | 32337 |
| Films / TV seasons / Unknown type | 17387 / 13965 / 985 |
| Titles with no IMDb match | 28.5% |
| Titles with no genre | 28.7% |
| Netflix originals | 15% |
| Non-English titles | 39% |
| Number of genres after grouping (incl. "Other") | 26 |
| Genres grouped into "Other" (fewer than 30 titles) | 29 |

## How the files connect

All four files share the column `title_key`. **Always join on `title_key`**, never on `title_clean`, because different titles can share a cleaned name (for example, "100 Meters" is two different films).

| File | One row = | Used for |
|---|---|---|
| `netflix_long_v1.csv` | One title in one half-year period | RQ2, RQ3, EDA, database |
| `netflix_imdb_final_v1.csv` | One title, with yearly totals | RQ1, EDA, database |
| `title_genres_v1.csv` | One title–genre pair | Genre EDA, database bridge table |
| `genre_indicators_v1.csv` | One title, with 0/1 genre columns | Regression models |

---

## File 1: `netflix_long_v1.csv`

One row per title per reporting period. A title appears only in periods where it passed Netflix's 50,000-hour threshold.

| Column | Type | Description | Notes |
|---|---|---|---|
| `title_key` | text | Unique title ID: `title_clean` and `raw_title` joined with " \| " | Join key for all files |
| `title_clean` | text | Title as Netflix lists it, cleaned: English part only, whitespace and punctuation tidied | Includes season label for TV (e.g., "#blackAF: Season 1"). Not unique on its own |
| `raw_title` | text | Title exactly as in the original Netflix report | Non-English titles appear as "English // Original" |
| `show_name` | text | Title with the season label removed | Same as `title_clean` for films. Use to group seasons of one show |
| `season_number` | number | Season number for TV | Blank for films, limited series, and TV titles without a season label |
| `is_limited_series` | TRUE/FALSE | Netflix labels the title a "Limited Series" | |
| `content_type` | text | "Film", "TV", or "Unknown" | From which sheet of the Netflix report the title came. Exclude "Unknown" from models |
| `period` | text | Reporting period, e.g., "2024 H1" | Seven periods: 2023 H1 to 2026 H1 |
| `report_year` | number | Year of the period | |
| `report_half` | text | "H1" (Jan–Jun) or "H2" (Jul–Dec) | |
| `period_start` | date | First day of the period | |
| `period_end` | date | Last day of the period | Used to compute title age |
| `hours_viewed` | number | Total hours watched worldwide in the period | Rounded by Netflix |
| `views` | number | Hours viewed divided by runtime; roughly the number of complete watch-throughs, not unique viewers | **Blank for all of 2023 H1** (not in that report) |
| `runtime_min` | number | Runtime in minutes, from Netflix | **For TV, the runtime of the whole season**, not one episode. Missing 2023 H1 values filled from the same title's later reports |
| `available_globally` | text | "Yes" if available in all Netflix regions during this period, otherwise "No" | |
| `release_date` | date | Date the title premiered on Netflix | Only present for titles that premiered on Netflix |
| `release_year` | number | Release year | From `release_date` when available, otherwise IMDb's start year. For TV, IMDb's year is when the series started, not the season |
| `title_age_years` | number | Years between release and the end of this period | Uses `release_date` when available; otherwise `report_year − release_year + 0.5` (approximate) |
| `is_original` | TRUE/FALSE | Netflix original, identified by having a Netflix premiere date |
| `is_non_english` | TRUE/FALSE | Title is non-English | Based on "//" in `raw_title` |
| `imdb_tconst` | text | IMDb title ID (e.g., "tt21816824") | Blank when there was no IMDb match. **Not unique**: all seasons of a show share the series ID |
| `imdb_match` | text | Result of matching the title to IMDb |
| `genres` | text | IMDb genres, up to three, comma-separated (e.g., "Action,Horror,Thriller") | Blank when no IMDb match. For TV, genres apply to the whole series. IMDb appears to list genres alphabetically, so the first genre is not necessarily the main one |

## File 2: `netflix_imdb_final_v1.csv`

One row per title. Contains the same title-level columns as File 1 (`title_key`, `title_clean`, `raw_title`, `show_name`, `season_number`, `is_limited_series`, `content_type`, `runtime_min`, `release_date`, `release_year`, `is_original`, `is_non_english`, `imdb_tconst`, `imdb_match`, `genres`), with the same definitions, plus:

| Column | Type | Description | Notes |
|---|---|---|---|
| `available_globally` | text | Global availability in the **most recent** period the title appeared | For year-specific availability, use the `avail_global_` columns |
| `hours_2023` … `hours_2026` | number | Total hours viewed in that year | 2023–2025 = H1 + H2 combined; **2026 = H1 only** |
| `views_2023` … `views_2026` | number | Total views in that year | **`views_2023` covers H2 only**; 2026 = H1 only |
| `n_reports_2023` … `n_reports_2026` | number | Number of half-year reports the title appeared in that year (1 or 2; max 1 for 2026) | A title with 1 report was counted for only half the year. Include as a control when comparing yearly totals |
| `avail_global_2023` … `avail_global_2026` | text | "Yes" if globally available in any reported period of that year | Use this (not `available_globally`) in year-specific models |

## File 3: `title_genres_v1.csv`

One row per title–genre pair. A title with three genres has three rows. Titles without an IMDb genre are not included.

| Column | Type | Description | Notes |
|---|---|---|---|
| `title_key` | text | Unique title ID | Links to Files 1, 2, 4 |
| `genre` | text | One IMDb genre | Genres with fewer than 30 titles are grouped as "Other" |

## File 4: `genre_indicators_v1.csv`

One row per title that has at least one genre.

| Column | Type | Description | Notes |
|---|---|---|---|
| `title_key` | text | Unique title ID | Links to Files 1, 2, 3 |
| `genre_*` | 0/1 | 1 if the title has that genre, otherwise 0 | One column per genre: `genre_Biography`, `genre_Documentary`, `genre_Drama`, `genre_History`, `genre_Comedy`, `genre_Romance`, `genre_Mystery`, `genre_Thriller`, `genre_Action`, `genre_Crime`, `genre_Sport`, `genre_Sci_Fi`, `genre_Reality_TV`, `genre_Horror`, `genre_Family`, `genre_Animation`, `genre_Adventure`, `genre_Music`, `genre_Fantasy`, `genre_War`, `genre_Talk_Show`, `genre_Western`, `genre_Other`, `genre_Musical`, `genre_Game_Show`, `genre_Short`. Hyphens replaced by underscores (e.g., `genre_Sci_Fi`). A title can have 1 in up to three columns. Titles without genres are not in this file, so joining with an inner join drops them |

---

## Known issues and how to handle them

1. **Missing hours or views do not mean zero.** A title is missing from a period because it was below 50,000 hours or not on Netflix then. Never fill these with 0.
2. **2023 H1 has no views.** Views-based analyses start at 2023 H2. Hours are available for all periods.
3. **2026 contains only H1.** 2026 yearly totals cover half a year and are not comparable to 2024–2025.
4. **Yearly totals mix one and two reports.** Check the `n_reports_` columns before comparing titles.
5. **TV runtime is per season**, so runtime only has a consistent meaning for films.
6. **About [28.5]% of titles have no IMDb match.** Unmatched titles are more often TV seasons and non-English titles, so genre results may under-represent them.
7. **`imdb_tconst` is not a unique key.** Seasons of the same show share one ID. Use `title_key`.
8. **Global availability can change between periods.** Use the period-level column (File 1) or the year-level `avail_global_` columns (File 2).

## Version history

| Version | Date | Changes |
|---|---|---|
| v1 | [21 Nov, 2026] | Initial release |