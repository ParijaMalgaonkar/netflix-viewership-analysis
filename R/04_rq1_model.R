# ==============================================================================
# Team 22 — Content Characteristics, Popularity, and Staying Power in
#           Netflix Viewership, 2023–2026
# File:     R/04_rq1_model.R
# Author:   Shantanu Mislankar (Member D)
# Purpose:  RQ1 — which title characteristics are associated with higher
#           views, holding the others fixed (separate models for 2024 and 2025).
# Inputs:   data/processed/netflix_imdb_final_v1.csv
#           data/processed/genre_indicators_v1.csv
#           data/processed/netflix_long_v1.csv
# Outputs:  figures/report_fig3_rq1_coefficients.png
#           figures/slide_fig4_rq1_coefficients.png
#           figures/rq1_diagnostics_2024.png, rq1_diagnostics_2025.png
#           figures/rq1_resid_<variable>_<year>.png (residuals vs. omitted variables)
#           output/report_table2_rq1_effects.csv
#           output/rq1_model_comparison.csv
#           output/rq1_max_vif.csv
#           output/rq1_full_model_summaries.txt
#           output/rq1_film_runtime_summaries.txt
# Run after: 00_theme.R, 01_cleaning.R. Run from the project root.
# Packages: tidyverse, broom, car, lubridate
# Data version: v1        Last updated: 2026-12-09
# ==============================================================================

library(tidyverse)
library(broom)
library(car)
library(lubridate)

source("R/00_theme.R")
dir.create("figures", showWarnings = FALSE)
dir.create("output", showWarnings = FALSE)

# ---- 1. Load data ------------------------------------------------------------
titles           <- read_csv("data/processed/netflix_imdb_final_v1.csv", show_col_types = FALSE)
genre_indicators <- read_csv("data/processed/genre_indicators_v1.csv",   show_col_types = FALSE)
netflix_long     <- read_csv("data/processed/netflix_long_v1.csv",       show_col_types = FALSE)

genre_vars <- c(
  "genre_Biography", "genre_Documentary", "genre_Drama", "genre_History",
  "genre_Comedy", "genre_Romance", "genre_Mystery", "genre_Thriller",
  "genre_Action", "genre_Crime", "genre_Sport", "genre_Sci_Fi",
  "genre_Reality_TV", "genre_Horror", "genre_Family", "genre_Animation",
  "genre_Adventure", "genre_Music", "genre_Fantasy", "genre_War",
  "genre_Talk_Show", "genre_Western", "genre_Other", "genre_Musical",
  "genre_Game_Show", "genre_Short"
)

# ---- 2. Build the 2024 and 2025 datasets -------------------------------------
# WHY: one model per year (not pooled), so each title appears once per model
#      and we can check whether effects are stable across years.
# WHY: a title counts as globally available in a year if it was available
#      globally in any report that year.
availability <- function(year) {
  netflix_long %>%
    filter(report_year == year) %>%
    group_by(title_key) %>%
    summarise(available = any(available_globally == "Yes", na.rm = TRUE), .groups = "drop") %>%
    rename(!!paste0("available_globally_", year) := available)
}

# NOTE: the inner join keeps only titles with IMDb genres, and "Unknown"
#       content type is excluded because the model needs film vs. TV.
# WHY: log10(views) because views are heavily right-skewed.
build_year <- function(year) {
  views_col <- paste0("views_", year)
  titles %>%
    inner_join(genre_indicators, by = "title_key") %>%
    left_join(availability(year), by = "title_key") %>%
    filter(!is.na(.data[[views_col]]), .data[[views_col]] > 0,
           content_type != "Unknown") %>%
    mutate(content_type = factor(content_type, levels = c("Film", "TV")),
           log_views = log10(.data[[views_col]]))
}

# WHY: complete cases on every model variable, so m1, m2, and m3 are fitted on
#      the same titles and their R² values can be compared.
model_vars <- function(year) {
  c("content_type", genre_vars, paste0("available_globally_", year), "release_year",
    "is_original", "is_non_english", paste0("n_reports_", year), "log_views")
}
d24 <- build_year(2024) %>% drop_na(all_of(model_vars(2024)))
d25 <- build_year(2025) %>% drop_na(all_of(model_vars(2025)))

# [USED IN] Report: Sec 2.3, Table 2 (n)
cat("Complete-case observations: 2024 =", nrow(d24), " 2025 =", nrow(d25), "\n")

# ---- 3. Progressive models ---------------------------------------------------
# WHY: m1 (content type only) -> m2 (+ genres) -> m3 (+ other characteristics)
#      shows how the TV-vs-film gap changes once confounders are added.
# WHY: n_reports controls for titles present in only one half-year report.
full_terms <- function(year) {
  c("content_type", genre_vars, paste0("available_globally_", year), "release_year",
    "is_original", "is_non_english", paste0("n_reports_", year))
}
fit_models <- function(d, year) {
  list(m1 = lm(log_views ~ content_type, data = d),
       m2 = lm(reformulate(c("content_type", genre_vars), "log_views"), data = d),
       m3 = lm(reformulate(full_terms(year), "log_views"), data = d))
}
mods24 <- fit_models(d24, 2024)
mods25 <- fit_models(d25, 2025)
m3_2024 <- mods24$m3
m3_2025 <- mods25$m3

# [USED IN] Report: Sec 3.2 (adjusted R², TV gap shrinking from m1 to m3)
model_comparison <- tibble(
  model = c("m1: Content type", "m2: Content type + genres", "m3: Full model"),
  adj_r2_2024 = map_dbl(mods24, ~ summary(.x)$adj.r.squared),
  adj_r2_2025 = map_dbl(mods25, ~ summary(.x)$adj.r.squared),
  tv_vs_film_pct_2024 = map_dbl(mods24, ~ (10^coef(.x)[["content_typeTV"]] - 1) * 100),
  tv_vs_film_pct_2025 = map_dbl(mods25, ~ (10^coef(.x)[["content_typeTV"]] - 1) * 100),
  n_2024 = map_int(mods24, nobs),
  n_2025 = map_int(mods25, nobs)
)
print(model_comparison)
write_csv(model_comparison, "output/rq1_model_comparison.csv")
capture.output(summary(m3_2024), summary(m3_2025),
               file = "output/rq1_full_model_summaries.txt")

# ---- 4. Film-only runtime models ---------------------------------------------
# WHY: TV runtime is the length of a whole season, so runtime is only modeled
#      for films. log10(runtime) makes the coefficient an elasticity.
# NOTE: genres with no variation among films are dropped from these models.
fit_runtime <- function(d, year) {
  films <- d %>%
    filter(content_type == "Film", !is.na(runtime_min), runtime_min > 0) %>%
    mutate(log_runtime = log10(runtime_min))
  varying <- genre_vars[map_lgl(films[genre_vars], ~ n_distinct(.x) > 1)]
  lm(reformulate(c(varying, setdiff(full_terms(year), "content_type"), "log_runtime"),
                 "log_views"), data = films)
}
runtime_2024 <- fit_runtime(d24, 2024)
runtime_2025 <- fit_runtime(d25, 2025)

# [USED IN] Report: Sec 3.2 (runtime elasticity)
print(bind_rows(
  tidy(runtime_2024, conf.int = TRUE) %>% filter(term == "log_runtime") %>% mutate(year = 2024),
  tidy(runtime_2025, conf.int = TRUE) %>% filter(term == "log_runtime") %>% mutate(year = 2025)
))
capture.output(summary(runtime_2024), summary(runtime_2025),
               file = "output/rq1_film_runtime_summaries.txt")

# ---- 5. Diagnostics and multicollinearity ------------------------------------
# WHY: residual-vs-fitted and QQ plots check constant spread and normality.
for (y in c(2024, 2025)) {
  png(sprintf("figures/rq1_diagnostics_%d.png", y), width = 2100, height = 1500, res = 300)
  par(mfrow = c(2, 2))
  plot(if (y == 2024) m3_2024 else m3_2025)
  dev.off()
}

# WHY: genres overlap, so VIF checks that no predictor is badly collinear.
# [USED IN] Report: Sec 2.3 (max VIF about 2) | Slides: slide 4 method box
max_vif <- tibble(year = c(2024, 2025),
                  max_vif = c(max(vif(m3_2024)), max(vif(m3_2025))))
print(max_vif)
write_csv(max_vif, "output/rq1_max_vif.csv")

# WHY: plotting residuals against variables left out of the model checks for
#      a missing predictor, as in the course's diagnostics lecture.
# NOTE: season numbers above 50 are years recorded as seasons, so they are dropped.
resid_check <- function(model, d, year) {
  d <- d %>%
    mutate(residual = residuals(model),
           release_month = month(release_date),
           season_number = if_else(season_number > 50, NA_real_, season_number))
  for (v in c("season_number", "is_limited_series", "release_month")) {
    p <- ggplot(filter(d, !is.na(.data[[v]])), aes(factor(.data[[v]]), residual)) +
      geom_boxplot(outlier.alpha = 0.25) +
      geom_hline(yintercept = 0, linetype = "dashed", colour = "gray45") +
      labs(x = v, y = "Residual") +
      theme_project(base_size = 11)
    save_project(sprintf("figures/rq1_resid_%s_%d.png", v, year), p)
  }
}
resid_check(m3_2024, d24, 2024)
resid_check(m3_2025, d25, 2025)

# ---- 6. Table 2: percent changes with 95% CIs --------------------------------
# WHY: % change = (10^b − 1) × 100 because the response is log10(views).
# WHY: Action is reported as the genre effect because it is a large genre;
#      Western had the largest coefficient but only 47 (2024) and 53 (2025)
#      titles, so its estimate is unstable.
terms_to_report <- tribble(
  ~term,                  ~label,
  "content_typeTV",       "TV vs Film",
  "available_globally_TRUE", "Globally available",
  "is_originalTRUE",      "Netflix Original",
  "is_non_englishTRUE",   "Non-English",
  "genre_Action",         "Action genre",
  "release_year",         "Release year (per year)"
)

effects <- function(model, year) {
  tidy(model, conf.int = TRUE) %>%
    mutate(term = str_replace(term, paste0("available_globally_", year), "available_globally_")) %>%
    inner_join(terms_to_report, by = "term") %>%
    transmute(year = as.character(year), characteristic = label,
              pct_change = (10^estimate - 1) * 100,
              ci_lower = (10^conf.low - 1) * 100,
              ci_upper = (10^conf.high - 1) * 100,
              p_value = p.value)
}
results <- bind_rows(effects(m3_2024, 2024), effects(m3_2025, 2025)) %>%
  arrange(year, match(characteristic, terms_to_report$label))
stopifnot(nrow(results) == 2 * nrow(terms_to_report))

# [USED IN] Report: Table 2, Sec 3.2, Abstract | Slides: slide 4, Table 1
table2 <- results %>%
  mutate(across(c(pct_change, ci_lower, ci_upper), ~ round(.x, 1)),
         p_value = signif(p_value, 3))
print(table2, n = Inf)
write_csv(table2, "output/report_table2_rq1_effects.csv")

# ---- 7. Figure: coefficient plot ---------------------------------------------
coef_plot <- function(data, base_size) {
  ggplot(data, aes(pct_change, characteristic, colour = year, shape = year)) +
    geom_vline(xintercept = 0, linetype = "dashed", colour = "gray50") +
    geom_errorbar(aes(xmin = ci_lower, xmax = ci_upper), width = 0.15,
                  position = position_dodge(width = 0.5)) +
    geom_point(size = 2.5, position = position_dodge(width = 0.5)) +
    labs(x = "Change in views (%)", y = NULL, colour = "Year", shape = "Year") +
    theme_project(base_size = base_size)
}
plot_data <- results %>%
  mutate(characteristic = factor(characteristic, levels = terms_to_report$label))

# [USED IN] Report: Figure 3, Sec 3.2
save_project("figures/report_fig3_rq1_coefficients.png",
             coef_plot(plot_data, 12), width = 6.5, height = 3)

# NOTE: the slide version leaves out release year to keep the slide simple.
# [USED IN] Slides: slide 4, Figure 4
save_project("figures/slide_fig4_rq1_coefficients.png",
             coef_plot(filter(plot_data, characteristic != "Release year (per year)") %>%
                         droplevels(), 12),
             width = 4.9, height = 3)
