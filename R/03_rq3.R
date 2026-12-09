# Author: Arina Serebryanik
# Member B - Netflix Data Analysis
# RQ3: Do later seasons keep Season 1's audience?
# Run 02_database.R first, then 03_rq3.R.
library(DBI); library(RSQLite); library(tidyverse); library(sandwich); library(lmtest)

dir.create("figures", showWarnings = FALSE)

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
ambiguous <- dbGetQuery(con, "SELECT show_name FROM titles
  WHERE season_number = 1 AND content_type = 'TV'
  GROUP BY show_name HAVING COUNT(*) > 1")$show_name
dbDisconnect(con)

genres <- read_csv("data/genre_indicators_v1.csv", show_col_types = FALSE)
gcols  <- c("genre_Drama","genre_Comedy","genre_Animation","genre_Adventure","genre_Action",
            "genre_Crime","genre_Romance","genre_Mystery","genre_Family","genre_Reality_TV","genre_Fantasy")

pairs <- pairs |>
  filter(!show_name %in% ambiguous) |>                 # drop shows with 2+ Season-1 titles
  mutate(retention = log10(later_views / s1_views)) |>
  inner_join(select(genres, title_key, all_of(gcols)), by = c("s1_key" = "title_key"))

ggplot(pairs, aes(retention)) + geom_histogram(bins = 60, fill = "#b20710") +
  geom_vline(xintercept = 0, linetype = 2)
ggsave("figures/rq3_hist.png", width = 7, height = 4.5)

ggplot(pairs, aes(factor(pmin(later_season, 8)), retention)) +
  geom_boxplot() +
  geom_hline(yintercept = 0, linetype = 2) + labs(x = "Later season number (8 = 8+)")
ggsave("rq3_box.png", width = 7, height = 4.5)

fml <- reformulate(c("later_season", gcols, "is_original", "is_non_english"), "retention")
m <- lm(fml, data = pairs)
# Pairs from the same show are not independent, so use show-clustered standard errors
print(coeftest(m, vcov = vcovCL(m, cluster = ~show_name)))
print(summary(m)$r.squared)

png("rq3_diagnostics.png", width = 1400, height = 600, res = 150)
par(mfrow = c(1, 2)); plot(m, which = 1); plot(m, which = 2); dev.off()

# Final report statistics
cat("Season pairs:", nrow(pairs), "\n")
cat("Unique shows:", n_distinct(pairs$show_name), "\n")
cat("Median retention:", 100 * 10^median(pairs$retention), "\n")
cat("Outperforming Season 1:", 100 * mean(pairs$retention > 0), "\n")

# Median retention by season
season_summary <- pairs |>
  mutate(season = pmin(later_season, 5)) |>
  group_by(season) |>
  summarise(
    n = n(),
    median_retention = 100 * 10^median(retention),
    .groups = "drop"
  )

print(season_summary)
write.csv(season_summary, "RQ3_season_summary.csv",
          row.names = FALSE)

# Table 3: Clustered confidence intervals
V <- vcovCL(m, cluster = ~show_name)
b <- coef(m)
se <- sqrt(diag(V))

table3 <- data.frame(
  Predictor = names(b),
  Coefficient = b,
  Retention_difference = 100 * (10^b - 1),
  CI_lower = 100 * (10^(b - 1.96 * se) - 1),
  CI_upper = 100 * (10^(b + 1.96 * se) - 1)
) |>
  filter(Predictor != "(Intercept)") |>
  mutate(across(where(is.numeric), ~round(.x, 4)))

print(table3)
write.csv(table3, "Table3_RQ3.csv", row.names = FALSE)

# Prepare figure data
plot_data <- pairs |>
  mutate(
    season = factor(
      pmin(later_season, 5),
      levels = 2:5,
      labels = c("S2", "S3", "S4", "S5+")
    ),
    retention_pct = 100 * 10^retention
  )

counts <- plot_data |> count(season)

# Figure 5: Written report
p_report <- ggplot(plot_data, aes(season, retention_pct)) +
  geom_boxplot(
    fill = "#B20710",
    alpha = 0.7,
    outlier.alpha = 0.15,
    outlier.size = 0.5
  ) +
  geom_hline(yintercept = 100, linetype = "dashed") +
  scale_y_log10(labels = function(x) paste0(x, "%")) +
  scale_x_discrete(
    labels = setNames(
      paste0(counts$season, "\n(n=", counts$n, ")"),
      counts$season
    )
  ) +
  labs(x = NULL, y = "% of Season 1 views") +
  theme_minimal(base_size = 13) +
  theme(axis.text.x = element_text(size = 9))

ggsave("figures/fig5.png",
       plot = p_report,
       width = 4.5, height = 3,
       dpi = 300, bg = "white")

# Figure 6: Presentation
p_presentation <- p_report +
  theme_minimal(base_size = 14)

ggsave("figures/figure6.png",
       plot = p_presentation,
       width = 7, height = 4.5,
       dpi = 300, bg = "white")

# Data-quality checks
cat("Maximum season:", max(pairs$later_season), "\n")
cat("Invalid seasons:", sum(pairs$later_season > 50), "\n")
cat("Ambiguous shows:",
    sum(pairs$show_name %in% ambiguous), "\n")

con_check <- dbConnect(SQLite(), "netflix.db")

missing_genres <- dbGetQuery(
  con_check,
  "SELECT title_key, imdb_match, genres
   FROM titles
   WHERE imdb_tconst IS NOT NULL
   AND TRIM(imdb_tconst) NOT IN ('', '\\N')
   AND (genres IS NULL
        OR TRIM(genres) IN ('', '\\N'))"
)

cat("Titles without genres:", nrow(missing_genres), "\n")
cat("Affected Season 1 observations:",
    sum(pairs$s1_key %in% missing_genres$title_key), "\n")
cat("Affected later-season observations:",
    sum(pairs$later_key %in% missing_genres$title_key), "\n")

dbDisconnect(con_check)

