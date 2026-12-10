# Content Characteristics, Popularity, and Staying Power in Netflix Viewership, 2023–2026

**Team 22:** Parija Malgaonkar, Shun Chiba, Arina Serebryanik, Shantanu Mislankar, Henry Wansiewicz

## Abstract

Netflix’s semi-annual *What We Watched* reports, published since late 2023, list viewing totals for nearly every title, making title-level analysis of streaming audiences possible for the first time. We combined all seven reports from January 2023 to June 2026 (32,337 films and TV seasons) with IMDb genres to ask which content characteristics are associated with higher viewership, which content keeps its audience as it ages, and whether later TV seasons retain Season 1’s audience. Viewing was highly concentrated: the top 5% of titles drew 52% of 2025 hours. Regression models holding other characteristics fixed showed that globally available titles had about 180% more views, the strongest association. Views fell about 65% per year in the first two years after release and slowly afterward, fastest early for Crime and longest for Romance. Later seasons drew a median of 70% of Season 1’s views.

## Research questions

1. **RQ1:** Which content characteristics are associated with higher viewership?
2. **RQ2:** How quickly do views decline as titles age, and does this differ by genre?
3. **RQ3:** Do later TV seasons keep Season 1’s audience?

## Data

- **Netflix, *What We Watched: A Netflix Engagement Report*:** seven half-year reports, 2023 H1 – 2026 H1 (about.netflix.com).
- **IMDb Non-Commercial Datasets, `title.basics.tsv.gz`:** https://developer.imdb.com/non-commercial-datasets/ (downloaded 2026-10-28).

Data files are **not** stored in this repository, following the course rules. Team members can download them from the shared Drive folder; others can request access from Parija. Place them as follows:

```
data/raw/netflix_titles_clean_long.csv   # stacked, IMDb-matched Netflix reports
data/raw/title.basics.tsv.gz             # IMDb
data/processed/                          # created by R/01_cleaning.R
```

`netflix_titles_clean_long.csv` was produced before the scripts in this repository: it stacks the seven reports, parses titles and seasons, and matches titles to IMDb. `R/01_cleaning.R` starts from that file. Column definitions are in [`data_dictionary.md`](data_dictionary.md).

## How to reproduce

1. Open `netflix-viewership-analysis.Rproj` in RStudio so all paths are relative to the project root.
2. Install the packages: `tidyverse`, `broom`, `car`, `lubridate`, `sandwich`, `lmtest`, `ggrepel`, `scales`, `patchwork`, `DBI`, `RSQLite`.
3. Run `source("R/99_run_all.R")`. It runs every script in order and writes figures to `figures/` and tables to `output/`.

| Script | Author | Produces |
|---|---|---|
| `R/00_theme.R` | Shun Chiba | Shared plot theme |
| `R/01_cleaning.R` | Parija Malgaonkar | Four processed data files |
| `R/01b_data_summary.R` | Parija Malgaonkar | Dataset numbers (Report Table 1) |
| `R/02_database.R`, `sql/queries.sql` | Arina Serebryanik | SQLite database, data-quality checks |
| `R/03_eda.R` | Shun Chiba | Report Figures 1–2, Appendix Figures A1–A5 |
| `R/04_rq1_model.R` | Shantanu Mislankar | RQ1: Report Table 2, Figure 3 |
| `R/05_rq2_staying_power.R` | Henry Wansiewicz | RQ2: Report Figure 4, Appendix Figure A6 |
| `R/06_rq3_retention.R` | Arina Serebryanik | RQ3: Report Figure 5, Appendix Table A1 |

## Repository structure

- `R/`: analysis scripts, run in numbered order
- `sql/`: SQL queries
- `figures/`: saved figures
- `output/`: result tables and model summaries
- `report/`: proposal, final report, and presentation (PDF)
- `data_dictionary.md`: column definitions and known data issues

## Known data issues

Netflix omits titles under 50,000 hours; 28.5% of titles have no IMDb match (more often TV and non-English titles); 208 show names have two Season 1 titles (excluded from RQ3); a few season numbers are years; 61 IMDb-matched titles have no genre. None of the last three affects any result.

## Use of generative AI

Team members used Claude (Anthropic) to help draft and debug R code, check analyses, and edit text. All code was run and all results were verified against the data by team members.
