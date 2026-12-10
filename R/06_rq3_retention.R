# ==============================================================================
# Team 22 — Content Characteristics, Popularity, and Staying Power in
#           Netflix Viewership, 2023–2026
# File:     R/06_rq3_retention.R
# Author:   Arina Serebryanik (Member B)
# Purpose:  RQ3 — do later seasons keep Season 1's audience? Pairs each later
#           season with Season 1 of the same show in the same period (SQL
#           self-join) and models the retention ratio.
# Inputs:   netflix.db (from 02_database.R)
#           data/processed/genre_indicators_v1.csv
# Outputs:  figures/report_fig5_retention.png
#           figures/slide_fig6_retention.png
#           figures/rq3_retention_hist.png
#           figures/rq3_diagnostics.png
#           output/report_tableA1_rq3_model.csv
#           output/rq3_season_summary.csv
# Run after: 02_database.R. Run from the project root.
# Packages: DBI, RSQLite, tidyverse, sandwich, lmtest
# Data version: v1        Last updated: 2026-12-09
# ==============================================================================

library(DBI)
library(RSQLite)
library(tidyverse)
library(sandwich)
library(lmtest)

dir.create("figures", showWarnings = FALSE)
dir.create("output", showWarnings = FALSE)

# ---- 1. Season pairs from the database ---------------------------------------
# WHY: comparing seasons within the same period removes period-wide changes in
#      viewing, so the ratio reflects the season, not the time of year.
# NOTE: 2023 H1 has no views, so it drops out of the pairs.
# [USED IN] Report: Sec 2.3 (SQL self-join) | Slides: slide 6 speaker notes
con <- dbConnect(SQLite(), "netflix.db")
pairs <- dbGetQuery(con, "
  SELECT t2.show_name, e2.period, t2.season_number AS later_season,
         e1.views AS s1_views, e2.views AS later_views,
         t1.title_key AS s1_key, t2.title_key AS later_key,
         t2.is_original, t2.is_non_english
  FROM titles t1
  JOIN titles t2     ON t1.show_name = t2.show_name AND t1.season_number = 1 AND t2.season_number > 1
  JOIN engagement e1 ON e1.title_key = t1.title_key
  JOIN engagement e2 ON e2.title_key = t2.title_key AND e2.period = e1.period
  WHERE t1.content_type = 'TV' AND t2.content_type = 'TV'
    AND e1.views IS NOT NULL AND e2.views IS NOT NULL")

# NOTE: 208 show names have two Season 1 titles (different shows with the same
#       name), so their pairs would mix shows. They are excluded.
ambiguous <- dbGetQuery(con, "SELECT show_name FROM titles
  WHERE season_number = 1 AND content_type = 'TV'
  GROUP BY show_name HAVING COUNT(*) > 1")$show_name

missing_genres <- dbGetQuery(con, "
  SELECT title_key FROM titles
  WHERE imdb_tconst IS NOT NULL AND TRIM(imdb_tconst) NOT IN ('', '\\N')
    AND (genres IS NULL OR TRIM(genres) IN ('', '\\N'))")
dbDisconnect(con)

# ---- 2. Retention ratio and genres -------------------------------------------
genres <- read_csv("data/processed/genre_indicators_v1.csv", show_col_types = FALSE)
gcols  <- c("genre_Drama", "genre_Comedy", "genre_Animation", "genre_Adventure", "genre_Action",
            "genre_Crime", "genre_Romance", "genre_Mystery", "genre_Family", "genre_Reality_TV",
            "genre_Fantasy")

# WHY: log10(later / Season 1) is 0 when a later season matches Season 1, and
#      ratios are skewed, so the log makes them symmetric.
pairs <- pairs |>
  filter(!show_name %in% ambiguous) |>
  mutate(retention = log10(later_views / s1_views)) |>
  inner_join(select(genres, title_key, all_of(gcols)), by = c("s1_key" = "title_key"))

# [USED IN] Report: Sec 3.3, Abstract | Slides: slide 6 (11,469 pairs, 1,138 shows, 70%, 12.3%)
cat("Season pairs:", nrow(pairs), "\n")
cat("Unique shows:", n_distinct(pairs$show_name), "\n")
cat("Median retention (%):", round(100 * 10^median(pairs$retention), 1), "\n")
cat("Outperforming Season 1 (%):", round(100 * mean(pairs$retention > 0), 1), "\n")

# [USED IN] Report: Sec 3.3, Figure 5 caption (76.9% at Season 2 to 60.0% at Season 5+)
season_summary <- pairs |>
  mutate(season = pmin(later_season, 5)) |>
  group_by(season) |>
  summarise(n = n(), median_retention = 100 * 10^median(retention), .groups = "drop")
print(season_summary)
write_csv(season_summary, "output/rq3_season_summary.csv")

# ---- 3. Exploration ----------------------------------------------------------
p_hist <- ggplot(pairs, aes(retention)) +
  geom_histogram(bins = 60, fill = "#b20710") +
  geom_vline(xintercept = 0, linetype = 2) +
  labs(x = "log10(later-season views / Season 1 views)", y = "Season pairs") +
  theme_minimal()
ggsave("figures/rq3_retention_hist.png", p_hist, width = 7, height = 4.5,
       dpi = 300, bg = "white")

# ---- 4. Model ----------------------------------------------------------------
fml <- reformulate(c("later_season", gcols, "is_original", "is_non_english"), "retention")
m <- lm(fml, data = pairs)

# WHY: one show contributes many pairs, so standard errors are clustered by show.
V <- vcovCL(m, cluster = ~show_name)
print(coeftest(m, vcov = V))
# [USED IN] Report: Sec 3.3 (R² = 0.149)
cat("R-squared:", round(summary(m)$r.squared, 3), "\n")

# WHY: check constant spread and normality of residuals.
png("figures/rq3_diagnostics.png", width = 1400, height = 600, res = 150)
par(mfrow = c(1, 2)); plot(m, which = 1); plot(m, which = 2)
dev.off()

# WHY: % difference = (10^b − 1) × 100 because retention is on the log10 scale.
# [USED IN] Report: Appendix Table A1, Sec 3.3 (−4.6% per season, Reality +38%,
#           Originals −12%) | Slides: slide 6 speaker notes
b  <- coef(m)
se <- sqrt(diag(V))
tableA1 <- tibble(
  predictor = names(b),
  coefficient = b,
  retention_difference_pct = 100 * (10^b - 1),
  ci_lower_pct = 100 * (10^(b - 1.96 * se) - 1),
  ci_upper_pct = 100 * (10^(b + 1.96 * se) - 1)
) |>
  filter(predictor != "(Intercept)") |>
  mutate(across(where(is.numeric), ~ round(.x, 4)))
print(tableA1)
write_csv(tableA1, "output/report_tableA1_rq3_model.csv")

# ---- 5. Figure: retention by season ------------------------------------------
plot_data <- pairs |>
  mutate(season = factor(pmin(later_season, 5), levels = 2:5,
                         labels = c("S2", "S3", "S4", "S5+")),
         retention_pct = 100 * 10^retention)
counts <- plot_data |> count(season)

p_report <- ggplot(plot_data, aes(season, retention_pct)) +
  geom_boxplot(fill = "#B20710", alpha = 0.7, outlier.alpha = 0.15, outlier.size = 0.5) +
  geom_hline(yintercept = 100, linetype = "dashed") +
  scale_y_log10(labels = function(x) paste0(x, "%")) +
  scale_x_discrete(labels = setNames(paste0(counts$season, "\n(n=", counts$n, ")"),
                                     counts$season)) +
  labs(x = NULL, y = "% of Season 1 views") +
  theme_minimal(base_size = 13) +
  theme(axis.text.x = element_text(size = 9))

# [USED IN] Report: Figure 5
ggsave("figures/report_fig5_retention.png", p_report,
       width = 4.5, height = 3, dpi = 300, bg = "white")
# [USED IN] Slides: slide 6, Figure 6
ggsave("figures/slide_fig6_retention.png", p_report + theme_minimal(base_size = 14),
       width = 7, height = 4.5, dpi = 300, bg = "white")

# ---- 6. Data-quality checks --------------------------------------------------
# [USED IN] Report: Sec 2.2 (data-quality sentence)
# NOTE: none of the known data issues reaches the RQ3 sample.
cat("Maximum later season in sample:", max(pairs$later_season), "\n")
cat("Season numbers above 50 in sample:", sum(pairs$later_season > 50), "\n")
cat("Ambiguous show names excluded:", length(ambiguous), "\n")
cat("IMDb-matched titles without genres:", nrow(missing_genres), "\n")
cat("Pairs involving those titles:",
    sum(pairs$s1_key %in% missing_genres$title_key | pairs$later_key %in% missing_genres$title_key), "\n")
