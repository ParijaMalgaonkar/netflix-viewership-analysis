# ==============================================================================
# Team 22 — Content Characteristics, Popularity, and Staying Power in
#           Netflix Viewership, 2023–2026
# File:     R/05_rq2_staying_power.R
# Author:   Henry Wansiewicz (Member E)
# Purpose:  RQ2 — staying power. Does viewing decline as titles age, and which
#           genres hold their audience longest?
#           Model: log10(views) ~ age * (top-6 genre indicators + TV) + controls,
#           one row per title per reporting period, SEs clustered by title.
# Inputs:   data/processed/netflix_long_<version>.csv
#           data/processed/genre_indicators_<version>.csv
# Outputs:  figures/report_fig4_staying_power.png   (Report Figure 4)
#           figures/slide_fig5_staying_power.png    (Slides Figure 5, slide 4)
#           figures/rq2_exploration.png             (model-choice check)
#           figures/rq2_diagnostics.png             (residual and QQ plots)
#           output/rq2_genre_slopes.csv             (per-genre % change per year)
#           output/rq2_key_numbers.csv              (numbers quoted in the text)
#           output/rq2_interaction_pvalues.csv      (regular vs clustered SEs)
#           output/rq2_model_clustered.txt          (full coefficient table)
#           output/rq2_model_regular.txt
# Run after: 01_cleaning.R (processed data), 00_theme.R
# Run from:  the project root, e.g. open netflix-viewership-analysis.Rproj, then
#            source("R/05_rq2_staying_power.R")
# Packages: dplyr, readr, tidyr, ggplot2, ggrepel, scales, sandwich, lmtest
# Data version: v1 (change `data_version` below when v2 is released)
# Last updated: 2026-12-08
# ==============================================================================

suppressMessages({
  library(dplyr); library(readr); library(tidyr)
  library(ggplot2); library(ggrepel); library(scales)
  library(sandwich); library(lmtest)
})

# ---- 0. Settings -------------------------------------------------------------
data_version <- "v1"                      # switch to "v2" when A releases it
data_dir <- "data/processed"
fig_dir  <- "figures"
out_dir  <- "output"
dir.create(fig_dir, showWarnings = FALSE)
dir.create(out_dir, showWarnings = FALSE)

long_file  <- file.path(data_dir, paste0("netflix_long_", data_version, ".csv"))
genre_file <- file.path(data_dir, paste0("genre_indicators_", data_version, ".csv"))
if (!file.exists(long_file)) {
  stop("Can't find ", long_file, ". Run this script from the project root ",
       "and put the processed data files in data/processed/.")
}

# Shared team theme (C). theme_project() and genre_palette come from this file.
if (file.exists("R/00_theme.R")) {
  source("R/00_theme.R")
} else {
  # NOTE: fallback only, so the script still runs if 00_theme.R is missing.
  #       The repo version always has R/00_theme.R.
  message("NOTE: R/00_theme.R not found; using a stand-in theme_project().")
  theme_project <- function(base_size = 11) {
    theme_minimal(base_size = base_size) +
      theme(panel.grid.minor = element_blank(),
            plot.title = element_text(face = "bold"))
  }
}

# ---- 1. Load data ------------------------------------------------------------
long   <- read_csv(long_file,  show_col_types = FALSE)
genres <- read_csv(genre_file, show_col_types = FALSE)

# WHY: the same six genres as C's genre-share figure (largest by total hours),
#      so RQ2 talks about the genres the audience sees in Figure 2.
top_genres <- c("Drama", "Comedy", "Action", "Crime", "Adventure", "Romance")
g_cols <- paste0("genre_", top_genres)

# ---- 2. Prepare model data ---------------------------------------------------
dat <- long %>%
  filter(!is.na(views), views > 0,            # NOTE: 2023 H1 has hours but no views
         !is.na(title_age_years),
         title_age_years <= 10,               # WHY: few titles older than 10 years
                                              #      are reported, so estimates there
                                              #      would rest on very little data
         content_type %in% c("Film", "TV")) %>%
  inner_join(genres %>% select(title_key, all_of(g_cols)), by = "title_key") %>%
  mutate(log_views = log10(views),            # WHY: views are heavily right-skewed
                                              #      (top 5% of titles = 52% of hours);
                                              #      log10 makes slopes % changes
         age       = title_age_years,
         tv        = as.numeric(content_type == "TV"),
         global    = as.numeric(available_globally == "Yes"),
         original  = as.numeric(is_original),
         non_eng   = as.numeric(is_non_english))

# NOTE: inner_join drops titles without IMDb genres (about 28.5% of titles,
#       more often TV and non-English), so results under-represent those groups.

n_rows   <- nrow(dat)
n_titles <- n_distinct(dat$title_key)
# [USED IN] Report: Sec 2.3 (RQ2 paragraph, "48,721 observations from 13,623 titles")
cat("Rows:", n_rows, " Titles:", n_titles,
    " Periods:", paste(sort(unique(dat$period)), collapse = ", "), "\n")

# ---- 3. Exploration: is a straight line in age reasonable? -------------------
# WHY: before fitting a linear age term, check that median log views fall
#      roughly linearly with age. If the binned medians follow the dashed
#      straight line, a linear age slope (constant % change per year) is a fair
#      summary.
explore <- dat %>%
  mutate(age_bin = floor(age * 2) / 2 + 0.25) %>%        # half-year bins
  group_by(content_type, age_bin) %>%
  summarise(median_log_views = median(log_views), n = n(), .groups = "drop") %>%
  filter(n >= 30)

fig_explore <- ggplot(dat, aes(age, log_views)) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE,
              colour = "grey50", linetype = "dashed", linewidth = 0.7) +
  geom_point(data = explore, aes(age_bin, median_log_views), size = 1.6) +
  geom_line(data = explore, aes(age_bin, median_log_views)) +
  facet_wrap(~ content_type) +
  labs(x = "Title age (years since release)",
       y = "Median log10(views) per half-year",
       caption = "Points: medians in half-year age bins (bins with 30+ titles). Dashed: linear fit.") +
  theme_project(base_size = 11)

ggsave(file.path(fig_dir, "rq2_exploration.png"), fig_explore,
       width = 7, height = 3.5, dpi = 300, bg = "white")

# ---- 4. Fit models -----------------------------------------------------------
genre_terms <- paste(g_cols, collapse = " + ")

# Full model: each genre and TV get their own age slope (age interactions).
# WHY: the interactions answer RQ2 directly; a positive age:genre coefficient
#      means that genre loses viewers more slowly than titles without it.
# WHY: factor(period) controls for platform-wide changes between reports.
f_full <- as.formula(paste0(
  "log_views ~ age * (", genre_terms, " + tv) + global + original + non_eng + factor(period)"))
m_full <- lm(f_full, data = dat)

# Simple model: one common age slope, used as a robustness check.
m_simple <- lm(as.formula(paste0(
  "log_views ~ age + ", genre_terms, " + tv + global + original + non_eng + factor(period)")),
  data = dat)

# WHY: the same title appears in up to six periods, so its rows are not
#      independent. Clustered SEs (sandwich::vcovCL) let a title's rows be
#      correlated and give honest uncertainty. This method was not covered in
#      class; it is explained in Report Sec 2.3 and on slide 4.
V_cl        <- vcovCL(m_full, cluster = ~ title_key)   # clustered by title
V_reg       <- vcov(m_full)                            # ordinary SEs
V_cl_simple <- vcovCL(m_simple, cluster = ~ title_key)

# ---- 5. Diagnostics ----------------------------------------------------------
# Residual-vs-fitted (linearity, equal variance) and QQ (normality) plots.
png(file.path(fig_dir, "rq2_diagnostics.png"), width = 2400, height = 1200, res = 300)
par(mfrow = c(1, 2))
plot(m_full, which = 1, sub.caption = "")
plot(m_full, which = 2, sub.caption = "")
par(mfrow = c(1, 1))
dev.off()
# NOTE: residuals are bounded below because Netflix omits titles under 50,000
#       hours; expect a straight lower edge in the residual plot.

# ---- 6. Percent changes per year ---------------------------------------------
# Linear combination of coefficients -> estimate, SE, 95% CI as % change per year
pct <- function(b) (10^b - 1) * 100
lincom <- function(model, V, w) {             # w: named weights on coefficients
  b  <- coef(model)
  wv <- setNames(rep(0, length(b)), names(b)); wv[names(w)] <- w
  est <- sum(wv * b); se <- sqrt(drop(t(wv) %*% V %*% wv))
  c(est = est, se = se, pct = pct(est),
    lo = pct(est - 1.96 * se), hi = pct(est + 1.96 * se),
    p = 2 * pnorm(-abs(est / se)))
}

# Average yearly change across the sample (average marginal effect of age)
w_ame <- c(age = 1,
           setNames(colMeans(dat[g_cols]), paste0("age:", g_cols)),
           "age:tv" = mean(dat$tv))
ame_cl  <- lincom(m_full,   V_cl,        w_ame)
ame_reg <- lincom(m_full,   V_reg,       w_ame)
simple  <- lincom(m_simple, V_cl_simple, c(age = 1))

# Per-genre yearly change: a title in only that genre, at the sample TV share
genre_slopes <- bind_rows(lapply(top_genres, function(g) {
  w <- c(age = 1, "age:tv" = mean(dat$tv)); w[paste0("age:genre_", g)] <- 1
  r <- lincom(m_full, V_cl, w)
  tibble(genre = g, pct_per_year = r[["pct"]], ci_lower = r[["lo"]],
         ci_upper = r[["hi"]], p_value = r[["p"]])
})) %>% arrange(desc(pct_per_year))

# Interaction tests: ordinary vs clustered SEs
int_terms <- c(paste0("age:", g_cols), "age:tv")
p_compare <- tibble(
  term  = int_terms,
  p_reg = coeftest(m_full, vcov. = V_reg)[int_terms, 4],
  p_cl  = coeftest(m_full, vcov. = V_cl)[int_terms, 4]
) %>% mutate(sig_reg = p_reg < .05, sig_cl = p_cl < .05)

se_ratio <- sqrt(V_cl["age", "age"] / V_reg["age", "age"])
r2       <- summary(m_full)$r.squared

# ---- 7. Print and save the numbers used in the deliverables ------------------
f1 <- function(x) sprintf("%.1f", x)

# [USED IN] Report: Abstract ("roughly 9–16% per year"), Sec 3.3 para 1,
#           Figure 4 labels | Slides: slide 4 callout ("−9% to −16%"),
#           Figure 5 labels, slide 5 RQ2 takeaway
cat("\n== Per-genre % change in views per year (clustered SEs) ==\n")
print(genre_slopes, n = Inf)

# [USED IN] Report: Sec 3.3 para 1 ("an average of 10.6% per year, 95% CI 9.8–11.4%")
#           | Slides: slide 4 speaker notes
cat("\n== Average % change in views per year (clustered SEs) ==\n")
cat(f1(ame_cl["pct"]), "% per year, 95% CI [", f1(ame_cl["lo"]), ",", f1(ame_cl["hi"]), "]\n")
cat("Ordinary-SE CI: [", f1(ame_reg["lo"]), ",", f1(ame_reg["hi"]), "]\n")
cat("Simple model (no interactions):", f1(simple["pct"]), "% per year, CI [",
    f1(simple["lo"]), ",", f1(simple["hi"]), "]\n")

# [USED IN] Report: Sec 3.3 para 1 (Romance p < 0.001, Crime p = 0.047; Comedy and
#           Adventure lose significance; SE ratio 1.8; R² = 0.19)
#           | Slides: slide 4 notes ("conclusions held")
cat("\n== Interaction p-values: ordinary vs clustered SEs ==\n"); print(p_compare)
cat("\nClustered/ordinary SE ratio for age:", f1(se_ratio), "\n")
cat("R-squared:", sprintf("%.3f", r2), "\n")

key_numbers <- tibble(
  quantity = c("rows", "titles", "ame_pct_per_year", "ame_ci_lower", "ame_ci_upper",
               "simple_pct_per_year", "simple_ci_lower", "simple_ci_upper",
               "se_ratio_age", "r_squared"),
  value = c(n_rows, n_titles, ame_cl[["pct"]], ame_cl[["lo"]], ame_cl[["hi"]],
            simple[["pct"]], simple[["lo"]], simple[["hi"]], se_ratio, r2)
)

write_csv(genre_slopes, file.path(out_dir, "rq2_genre_slopes.csv"))
write_csv(key_numbers,  file.path(out_dir, "rq2_key_numbers.csv"))
write_csv(p_compare,    file.path(out_dir, "rq2_interaction_pvalues.csv"))
capture.output(coeftest(m_full, vcov. = V_cl),
               file = file.path(out_dir, "rq2_model_clustered.txt"))
capture.output(coeftest(m_full, vcov. = V_reg),
               file = file.path(out_dir, "rq2_model_regular.txt"))

# NOTE: titles that fall below 50,000 hours disappear from the reports, so the
#       data contain only titles still being watched. True decline is probably
#       steeper than estimated here (Report Sec 4, limitations).

# ---- 8. Figure: predicted views by title age, by genre -----------------------
# Predicted views by age for a title in only genre g; other covariates at
# their sample means (period effects averaged over periods).
X    <- model.matrix(m_full)
base <- colMeans(X)
ages <- seq(0, 10, by = 0.25)

pred <- bind_rows(lapply(top_genres, function(g) {
  bind_rows(lapply(ages, function(a) {
    x <- base
    x[g_cols] <- 0; x[paste0("genre_", g)] <- 1
    x["age"] <- a
    x[paste0("age:", g_cols)] <- 0; x[paste0("age:genre_", g)] <- a
    x["age:tv"] <- a * base["tv"]
    tibble(genre = g, age = a, views = 10^sum(x * coef(m_full)))
  }))
}))

# Labels use a true minus sign (U+2212), matching the slide
lab <- pred %>% filter(age == max(age)) %>%
  left_join(genre_slopes, by = "genre") %>%
  mutate(label = sub("-", "−", sprintf("%s (%.1f%%/yr)", genre, pct_per_year), fixed = TRUE),
         label_short = sub("-", "−", sprintf("%s %.1f%%", genre, pct_per_year), fixed = TRUE))

make_fig <- function(base_size, label_size, x_max, label_col = "label") {
  ggplot(pred, aes(age, views, colour = genre)) +
    geom_line(linewidth = 0.9) +
    geom_text_repel(data = lab, aes(label = .data[[label_col]]), hjust = 0,
                    direction = "y", nudge_x = 0.4, xlim = c(10.3, NA),
                    box.padding = 0.15, segment.colour = "grey70", size = label_size,
                    min.segment.length = 0, seed = 1) +
    scale_colour_manual(values = genre_palette[top_genres]) +
    scale_y_log10(breaks = c(1e5, 2e5, 3e5, 5e5, 7e5, 1e6),
                  labels = label_number(scale_cut = cut_short_scale())) +
    scale_x_continuous(breaks = seq(0, 10, by = 2), limits = c(0, x_max),
                       expand = expansion(mult = c(0.01, 0))) +
    labs(x = "Title age (years since release)",
         y = "Predicted views (log scale)") +
    theme_project(base_size = base_size) +
    theme(legend.position = "none",
          axis.title.x = element_text(margin = margin(t = 8)),
          axis.title.y = element_text(margin = margin(r = 8)))
}

# If the stand-in theme is used, genre_palette may not exist: fall back to defaults.
if (!exists("genre_palette")) genre_palette <- setNames(scales::hue_pal()(6), top_genres)

# [USED IN] Slides: slide 4, Figure 5 (5.3 x 3 in)
fig_slide <- make_fig(base_size = 11, label_size = 3.3, x_max = 14.5)
ggsave(file.path(fig_dir, "slide_fig5_staying_power.png"), fig_slide,
       width = 5.3, height = 3, dpi = 300, bg = "white")

# [USED IN] Report: Figure 4 (printed 3 in wide, so drawn at 4.5 x 3 in with
#           13 pt text; shorter labels "Genre -X.X%", caption says "per year")
fig_report <- make_fig(base_size = 13, label_size = 3.8, x_max = 16.4,
                       label_col = "label_short")
ggsave(file.path(fig_dir, "report_fig4_staying_power.png"), fig_report,
       width = 4.5, height = 3, dpi = 300, bg = "white")

cat("\nSaved figures to", fig_dir, "and tables to", out_dir, "\n")

if (interactive()) print(fig_report)   # show the report figure in RStudio's Plots pane
