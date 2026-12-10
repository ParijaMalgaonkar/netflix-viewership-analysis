# ==============================================================================
# Team 22 — Content Characteristics, Popularity, and Staying Power in
#           Netflix Viewership, 2023–2026
# File:     R/03_eda.R
# Author:   Shun Chiba (Member C)
# Purpose:  Exploratory data analysis: viewing concentration, genre shares,
#           view distributions, global availability, and genre correlations.
# Inputs:   data/processed/netflix_long_v1.csv
#           data/processed/netflix_imdb_final_v1.csv
#           data/processed/title_genres_v1.csv
# Outputs:  figures/report_fig1_concentration.png, slide_fig2_concentration.png
#           figures/report_fig2_genre_share.png,   slide_fig3_genre_share.png
#           figures/report_figA1_view_distribution.png ... report_figA5_genre_correlation.png
#           output/concentration_summary.csv, genre_trends.csv, annual_views_summary.csv,
#           global_views_summary.csv, hours_by_period.csv, genre correlation tables,
#           and data-overview tables
# Run after: 00_theme.R, 01_cleaning.R. Run from the project root.
# Packages: tidyverse, ggrepel
# Data version: v1        Last updated: 2026-12-09
# ==============================================================================

library(tidyverse)
library(ggrepel)

source("R/00_theme.R")

set.seed(22)

# ---- 1. Load data ------------------------------------------------------------

data_version <- "v1"

netflix_long <- read_csv(
  paste0("data/processed/netflix_long_", data_version, ".csv"),
  show_col_types = FALSE
)

netflix_final <- read_csv(
  paste0("data/processed/netflix_imdb_final_", data_version, ".csv"),
  show_col_types = FALSE
)

title_genres <- read_csv(
  paste0("data/processed/title_genres_", data_version, ".csv"),
  show_col_types = FALSE
)

dir.create("figures", showWarnings = FALSE)
dir.create("output", showWarnings = FALSE)

# ---- 2. Data overview --------------------------------------------------------

# [USED IN] Report: Sec 2.1 (data overview checks)

titles_by_period <- netflix_long |>
  group_by(period) |>
  summarise(n_titles = n_distinct(title_key))

titles_by_type <- netflix_final |>
  count(content_type, name = "n_titles")

print(titles_by_period)
print(titles_by_type)

write_csv(titles_by_period, "output/titles_by_period.csv")
write_csv(titles_by_type, "output/titles_by_type.csv")

# Missing values by column

missing_values <- tibble(
  variable = names(netflix_final),
  missing_count = colSums(is.na(netflix_final))
) |>
  mutate(
    missing_pct = round(
      missing_count / nrow(netflix_final) * 100, 2
    )
  ) |>
  arrange(desc(missing_pct))

print(missing_values, n = Inf)

write_csv(missing_values, "output/missing_values.csv")

# Numeric variable ranges

# WHY: Check for implausible values in numeric variables.

numeric_ranges <- netflix_final |>
  select(where(is.numeric)) |>
  summarise(
    across(
      everything(),
      list(
        min = ~ min(.x, na.rm = TRUE),
        max = ~ max(.x, na.rm = TRUE)
      )
    )
  ) |>
  pivot_longer(
    everything(),
    names_to = c("variable", ".value"),
    names_pattern = "(.*)_(min|max)$"
  )

print(numeric_ranges, n = Inf)

write_csv(numeric_ranges, "output/numeric_ranges.csv")

# Check runtime and title age

netflix_long |>
  summarise(
    zero_runtime = sum(runtime_min == 0, na.rm = TRUE),
    negative_age = sum(title_age_years < 0, na.rm = TRUE),
    min_age = min(title_age_years, na.rm = TRUE),
    max_age = max(title_age_years, na.rm = TRUE)
  ) |>
  print()

# ---- 3. Annual viewership summary --------------------------------------------

# [USED IN] Report: Sec 3.1 (median and mean views) | Proposal: Plan

# WHY: Compare mean and median views to assess right-skewness.

annual_views <- netflix_final |>
  filter(content_type %in% c("Film", "TV")) |>
  select(title_key, content_type, views_2024, views_2025) |>
  pivot_longer(
    cols = c(views_2024, views_2025),
    names_to = "year",
    names_prefix = "views_",
    values_to = "views"
  ) |>
  filter(!is.na(views)) |>
  group_by(year, content_type) |>
  summarise(
    n_titles = n_distinct(title_key),
    median_views = median(views),
    mean_views = mean(views),
    .groups = "drop"
  )

print(annual_views)

write_csv(annual_views, "output/annual_views_summary.csv")

# ---- 4. View distribution ---------------------------------------------------

# [USED IN] Report: Figure A1, Sec 3.1 | Proposal: Plan

# WHY: Log transformation reduces the strong right-skewness.
# NOTE: Views are not reported for 2023 H1.

view_distribution <- netflix_long |>
  filter(
    content_type %in% c("Film", "TV"),
    !is.na(views),
    views > 0
  ) |>
  select(content_type, views) |>
  mutate(log_views = log10(views)) |>
  pivot_longer(
    cols = c(views, log_views),
    names_to = "scale",
    values_to = "value"
  ) |>
  mutate(
    scale = factor(
      scale,
      levels = c("views", "log_views"),
      labels = c("Raw views", "Log10 views")
    )
  )

p_view_distribution <- ggplot(
  view_distribution,
  aes(x = value, fill = content_type)
) +
  geom_histogram(bins = 40, color = "white", linewidth = 0.2) +
  facet_grid(content_type ~ scale, scales = "free_x") +
  scale_x_continuous(
    labels = scales::label_number(
      scale_cut = scales::cut_short_scale()
    )
  ) +
  scale_y_log10(
    labels = scales::label_comma()
  ) +
  scale_fill_manual(
    values = c(
      "Film" = "#286B83",
      "TV" = "#A45124"
    )
  ) +
  labs(
    x = NULL,
    y = "Number of titles"
  ) +
  theme_project(base_size = 13) +
  theme(legend.position = "none")

print(p_view_distribution)

save_project(
  "figures/report_figA1_view_distribution.png",
  p_view_distribution,
  width = 6.5,
  height = 4.5
)


# ---- 5. Hours by period ------------------------------------------------------

# [USED IN] Report: Figure A2, Sec 2.2 (96.8B hours in 2026 H1)

hours_by_period <- netflix_long |>
  group_by(period) |>
  summarise(
    total_hours = sum(hours_viewed, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(hours_billions = total_hours / 1e9)

print(hours_by_period)

write_csv(
  hours_by_period,
  "output/hours_by_period.csv"
)

p_hours_by_period <- ggplot(
  hours_by_period,
  aes(x = period, y = hours_billions)
) +
  geom_col(
    fill = "#286B83",
    width = 0.7
  ) +
  geom_text(
    aes(label = sprintf("%.1f", hours_billions)),
    vjust = -0.5,
    size = 4
  ) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.12))
  ) +
  labs(
    x = NULL,
    y = "Viewing hours (billions)"
  ) +
  theme_project(base_size = 13) +
  theme(
    panel.grid.major.x = element_blank()
  )

print(p_hours_by_period)

save_project(
  "figures/report_figA2_hours_by_period.png",
  p_hours_by_period,
  width = 6.5,
  height = 4
)


# ---- 6. Views by genre -------------------------------------------------------

# [USED IN] Report: Figure A3, Sec 3.1

# NOTE: Titles can belong to multiple genres.

genre_views <- netflix_long |>
  filter(
    content_type %in% c("Film", "TV"),
    !is.na(views),
    views > 0
  ) |>
  select(title_key, content_type, views) |>
  inner_join(
    title_genres,
    by = "title_key",
    relationship = "many-to-many"
  ) |>
  mutate(log_views = log10(views))

# Order genres by pooled median views

genre_order <- genre_views |>
  group_by(genre) |>
  summarise(
    median_views = median(log_views),
    .groups = "drop"
  ) |>
  arrange(median_views) |>
  pull(genre)

genre_views <- genre_views |>
  mutate(
    genre = factor(genre, levels = genre_order)
  )

p_views_by_genre <- ggplot(
  genre_views,
  aes(x = log_views, y = genre, fill = content_type)
) +
  geom_boxplot(
    outlier.shape = NA,
    width = 0.65
  ) +
  facet_wrap(~ content_type, nrow = 1) +
  scale_fill_manual(
    values = c(
      "Film" = "#286B83",
      "TV" = "#A45124"
    )
  ) +
  labs(
    x = "Log10 views",
    y = NULL
  ) +
  theme_project(base_size = 13) +
  theme(
    legend.position = "none",
    panel.grid.major.y = element_blank()
  )

print(p_views_by_genre)

save_project(
  "figures/report_figA3_views_by_genre.png",
  p_views_by_genre,
  width = 6.5,
  height = 7.5
)


# ---- 7. Global availability --------------------------------------------------

# [USED IN] Report: Figure A4, Sec 3.1

# NOTE: Availability is measured in each reporting period.
# The comparison is descriptive.

global_views <- netflix_long |>
  filter(
    available_globally %in% c("Yes", "No"),
    !is.na(views),
    views > 0
  ) |>
  mutate(log_views = log10(views))

global_summary <- global_views |>
  group_by(available_globally) |>
  summarise(
    n_observations = n(),
    median_views = median(views),
    mean_views = mean(views),
    .groups = "drop"
  )

print(global_summary)

write_csv(
  global_summary,
  "output/global_views_summary.csv"
)

p_global <- ggplot(
  global_views,
  aes(
    x = available_globally,
    y = log_views,
    fill = available_globally
  )
) +
  geom_boxplot(
    outlier.shape = NA,
    width = 0.5
  ) +
  scale_fill_manual(
    values = c(
      "No" = "#A6CEE3",
      "Yes" = "#286B83"
    )
  ) +
  labs(
    x = "Available globally",
    y = "Log10 views"
  ) +
  theme_project(base_size = 13) +
  theme(
    legend.position = "none",
    panel.grid.major.x = element_blank()
  )

print(p_global)

save_project(
  "figures/report_figA4_global.png",
  p_global,
  width = 6.5,
  height = 4
)


# ---- 8. Viewing concentration ------------------------------------------------

# [USED IN] Report: Figure 1, Sec 3.1 | Slides: slide 3, Figure 2

# WHY: Measure how viewing hours are concentrated among popular titles.

hours_2025 <- netflix_long |>
  filter(report_year == 2025) |>
  group_by(title_key) |>
  summarise(
    total_hours = sum(hours_viewed, na.rm = TRUE),
    .groups = "drop"
  ) |>
  arrange(desc(total_hours))

concentration_all <- hours_2025 |>
  mutate(
    pct_rank = row_number() / n(),
    cum_share = cumsum(total_hours) / sum(total_hours),
    genre = "All titles"
  )

# Calculate top 1% and top 5% shares

n_titles_2025 <- nrow(hours_2025)

top_1 <- sum(
  head(hours_2025$total_hours, ceiling(n_titles_2025 * 0.01))
) / sum(hours_2025$total_hours)

top_5 <- sum(
  head(hours_2025$total_hours, ceiling(n_titles_2025 * 0.05))
) / sum(hours_2025$total_hours)

cat("2025 titles:", n_titles_2025, "\n")
cat("Top 1%:", scales::percent(top_1, accuracy = 0.1), "\n")
cat("Top 5%:", scales::percent(top_5, accuracy = 0.1), "\n")

concentration_summary <- tibble(
  n_titles = n_titles_2025,
  top_1_share = top_1,
  top_5_share = top_5
)

write_csv(
  concentration_summary,
  "output/concentration_summary.csv"
)

# NOTE: Titles can belong to multiple genres.
# Each genre curve uses the total hours within that genre.

concentration_genres <- hours_2025 |>
  inner_join(title_genres, by = "title_key") |>
  filter(genre %in% c("Drama", "Comedy", "Action", "Crime")) |>
  group_by(genre) |>
  arrange(desc(total_hours), .by_group = TRUE) |>
  mutate(
    pct_rank = row_number() / n(),
    cum_share = cumsum(total_hours) / sum(total_hours)
  ) |>
  ungroup()

concentration_data <- bind_rows(
  concentration_all,
  concentration_genres
) |>
  mutate(
    genre = factor(
      genre,
      levels = c("All titles", "Drama", "Comedy", "Action", "Crime")
    )
  )

concentration_palette <- c(
  "All titles" = "#14293C",
  genre_palette[c("Drama", "Comedy", "Action", "Crime")]
)

p_concentration <- ggplot(
  concentration_data,
  aes(x = pct_rank, y = cum_share, color = genre)
) +
  geom_abline(
    slope = 1,
    intercept = 0,
    linetype = "dotted",
    color = "grey70"
  ) +
  geom_line(
    aes(linetype = genre, linewidth = genre)
  ) +
  geom_point(
    data = tibble(
      pct_rank = c(0.01, 0.05),
      cum_share = c(top_1, top_5)
    ),
    aes(x = pct_rank, y = cum_share),
    inherit.aes = FALSE,
    color = "#14293C",
    size = 2
  ) +
  annotate(
    "text",
    x = 0.04,
    y = top_1,
    label = paste0(
      "Top 1%: ",
      scales::percent(top_1, accuracy = 0.1)
    ),
    hjust = 0,
    size = 3.3
  ) +
  annotate(
    "text",
    x = 0.09,
    y = top_5,
    label = paste0(
      "Top 5%: ",
      scales::percent(top_5, accuracy = 0.1)
    ),
    hjust = 0,
    size = 3.3
  ) +
  scale_color_manual(values = concentration_palette) +
  scale_linetype_manual(
    values = c(
      "All titles" = "solid",
      "Drama" = "dashed",
      "Comedy" = "dashed",
      "Action" = "dashed",
      "Crime" = "dashed"
    )
  ) +
  scale_linewidth_manual(
    values = c(
      "All titles" = 1.1,
      "Drama" = 0.6,
      "Comedy" = 0.6,
      "Action" = 0.6,
      "Crime" = 0.6
    )
  ) +
  scale_x_continuous(
    labels = scales::label_percent(),
    breaks = seq(0, 1, 0.25),
    limits = c(0, 1)
  ) +
  scale_y_continuous(
    labels = scales::label_percent(),
    breaks = seq(0, 1, 0.25),
    limits = c(0, 1)
  ) +
  labs(
    x = "Share of titles",
    y = "Cumulative share of hours",
    color = NULL,
    linetype = NULL,
    linewidth = NULL
  ) +
  theme_project(base_size = 13) +
  theme(
    legend.position = "bottom",
    legend.text = element_text(size = 9)
  )

print(p_concentration)

save_project(
  "figures/report_fig1_concentration.png",
  p_concentration +
    labs(y = "Cumulative share\nof hours") +
    theme(
      legend.position = "bottom",
      legend.text = element_text(size = 8),
      legend.key.width = grid::unit(0.6, "cm"),
      legend.spacing.x = grid::unit(0.1, "cm")
    ) +
    guides(
      color = guide_legend(nrow = 2),
      linetype = guide_legend(nrow = 2),
      linewidth = guide_legend(nrow = 2)
    ),
  width = 4.5,
  height = 3
)

# Slide-size version
save_project(
  "figures/slide_fig2_concentration.png",
  p_concentration +
    theme_project(base_size = 16) +
    theme(
      legend.position = "bottom",
      legend.text = element_text(size = 12)
    ),
  width = 7,
  height = 4.2
)

# ---- 9. Genre trends ---------------------------------------------------------

# [USED IN] Report: Figure 2, Sec 3.1 | Slides: slide 3, Figure 3

# NOTE: Multi-genre titles count toward each applicable genre.
# Genre shares can therefore sum to more than 100%.

genre_hours <- netflix_long |>
  select(title_key, period, hours_viewed) |>
  inner_join(
    title_genres,
    by = "title_key",
    relationship = "many-to-many"
  ) |>
  group_by(period, genre) |>
  summarise(
    genre_hours = sum(hours_viewed, na.rm = TRUE),
    .groups = "drop"
  )

# Select the six genres with the most viewing hours

top_genres <- genre_hours |>
  group_by(genre) |>
  summarise(
    total_genre_hours = sum(genre_hours),
    .groups = "drop"
  ) |>
  slice_max(total_genre_hours, n = 6, with_ties = FALSE) |>
  pull(genre)

print(top_genres)

# Calculate each genre's share of total viewing hours

genre_trends <- genre_hours |>
  filter(genre %in% top_genres) |>
  left_join(
    hours_by_period |>
      select(period, total_hours),
    by = "period"
  ) |>
  mutate(
    share = genre_hours / total_hours
  ) |>
  arrange(period, genre)

print(genre_trends, n = Inf)

write_csv(
  genre_trends,
  "output/genre_trends.csv"
)

# [USED IN] Report: Sec 3.1 (Drama 45.5% to 48.5%)
drama_summary <- genre_trends |>
  filter(
    genre == "Drama",
    period %in% c("2023 H1", "2026 H1")
  ) |>
  mutate(
    share_pct = round(share * 100, 1)
  )

print(drama_summary)

period_order <- sort(unique(genre_trends$period))

genre_trends <- genre_trends |>
  mutate(
    period_index = match(period, period_order)
  )

end_labels <- genre_trends |>
  filter(period_index == length(period_order))

p_genre_trends <- ggplot(
  genre_trends,
  aes(
    x = period_index,
    y = share,
    color = genre,
    group = genre
  )
) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 1.8) +
  geom_text_repel(
    data = end_labels,
    aes(label = genre),
    direction = "y",
    nudge_x = 0.3,
    hjust = 0,
    size = 3.2,
    segment.color = NA,
    box.padding = 0.25,
    max.overlaps = Inf,
    seed = 22,
    show.legend = FALSE
  ) +
  scale_color_manual(values = genre_palette) +
  scale_x_continuous(
    breaks = seq_along(period_order),
    labels = period_order,
    expand = expansion(add = c(0.2, 1.8))
  ) +
  scale_y_continuous(
    labels = scales::label_percent()
  ) +
  labs(
    x = NULL,
    y = "Share of viewing hours"
  ) +
  theme_project(base_size = 13) +
  theme(
    legend.position = "none",
    axis.text.x = element_text(
      angle = 45,
      hjust = 1
    ),
    panel.grid.major.x = element_blank()
  )

print(p_genre_trends)

save_project(
  "figures/report_fig2_genre_share.png",
  p_genre_trends,
  width = 4.5,
  height = 3
)

# Slide-size version
save_project(
  "figures/slide_fig3_genre_share.png",
  p_genre_trends +
    theme_project(base_size = 16) +
    theme(
      legend.position = "none",
      axis.text.x = element_text(
        angle = 45,
        hjust = 1
      ),
      panel.grid.major.x = element_blank()
    ),
  width = 7,
  height = 4.2
)

# ---- 10. Genre correlation ---------------------------------------------------

# [USED IN] Report: Figure A5, Sec 3.1 | Slides: slide 4 method box (max r = 0.49)

# WHY: Check correlations between genre indicators before modeling.

genre_indicators <- title_genres |>
  distinct(title_key, genre) |>
  mutate(indicator = 1) |>
  pivot_wider(
    names_from = genre,
    values_from = indicator,
    values_fill = 0
  )

genre_order <- unique(title_genres$genre)

cat("Number of titles:", nrow(genre_indicators), "\n")
cat("Number of genres:", length(genre_order), "\n")

genre_cor <- genre_indicators |>
  select(all_of(genre_order)) |>
  cor(method = "pearson")

cor_pairs <- as.data.frame(as.table(genre_cor)) |>
  as_tibble() |>
  rename(
    Genre1 = Var1,
    Genre2 = Var2,
    Correlation = Freq
  ) |>
  filter(
    match(Genre1, genre_order) >
      match(Genre2, genre_order)
  ) |>
  arrange(desc(abs(Correlation)))

high_cor_pairs <- cor_pairs |>
  filter(abs(Correlation) > 0.3)

print(high_cor_pairs)

cat(
  "Maximum absolute correlation:",
  max(abs(cor_pairs$Correlation)),
  "\n"
)

cat(
  "Pairs with |r| > 0.5:",
  sum(abs(cor_pairs$Correlation) > 0.5),
  "\n"
)

write_csv(
  high_cor_pairs,
  "output/high_correlation_genre_pairs.csv"
)

write_csv(
  cor_pairs,
  "output/all_genre_correlation_pairs.csv"
)

heatmap_data <- cor_pairs |>
  mutate(
    Genre1 = factor(
      Genre1,
      levels = rev(genre_order)
    ),
    Genre2 = factor(
      Genre2,
      levels = genre_order
    )
  )

p_genre_cor <- ggplot(
  heatmap_data,
  aes(
    x = Genre2,
    y = Genre1,
    fill = Correlation
  )
) +
  geom_tile(
    color = "grey95",
    linewidth = 0.2
  ) +
  scale_fill_gradient2(
    low = "#2166AC",
    mid = "#F7F5F4",
    high = "#B2182B",
    midpoint = 0,
    limits = c(-1, 1),
    breaks = seq(-1, 1, by = 0.5),
    name = "Pearson r"
  ) +
  scale_x_discrete(drop = FALSE) +
  scale_y_discrete(drop = FALSE) +
  coord_fixed() +
  labs(
    x = NULL,
    y = NULL
  ) +
  theme_project(base_size = 13) +
  theme(
    axis.text.x = element_text(
      angle = 60,
      hjust = 1,
      size = 8
    ),
    axis.text.y = element_text(size = 8),
    panel.grid = element_blank(),
    legend.position = "right",
    legend.title = element_text(size = 10),
    legend.text = element_text(size = 9)
  )

print(p_genre_cor)

save_project(
  "figures/report_figA5_genre_correlation.png",
  p_genre_cor,
  width = 6.5,
  height = 6
)
