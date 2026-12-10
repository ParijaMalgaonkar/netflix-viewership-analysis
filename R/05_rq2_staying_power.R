# ==============================================================================
# Team 22 — Content Characteristics, Popularity, and Staying Power in
#           Netflix Viewership, 2023–2026
# File:     R/05_rq2_staying_power.R
# Author:   Henry Wansiewicz (Member E)
# Purpose:  RQ2 — staying power: how fast views decline with title age, by genre.
# Inputs:   data/processed/netflix_long_v1.csv
#           data/processed/genre_indicators_v1.csv
# Outputs:  figures/report_fig4_staying_power.png
#           figures/slide_fig5_staying_power.png
#           figures/report_figA6_age_exploration.png
#           figures/rq2_diagnostics.png
#           output/rq2_genre_slopes.csv
#           output/rq2_model_clustered.txt
#           output/rq2_piecewise_slopes.csv
# Run after: 00_theme.R, 01_cleaning.R. Run from the project root.
# Packages: dplyr, readr, tidyr, ggplot2, ggrepel, scales, patchwork, sandwich,
#           lmtest
# Data version: v1        Last updated: 2026-12-09
# ==============================================================================

suppressMessages({
  library(dplyr); library(readr); library(tidyr)
  library(ggplot2); library(ggrepel); library(scales); library(patchwork)
  library(sandwich); library(lmtest)
})

# ---- 0. Paths and theme -----------------------------------------------------
# NOTE: run from the project root; all paths are relative.
data_dir <- "data/processed"
fig_dir  <- "figures"
out_dir  <- "output"
dir.create(fig_dir, showWarnings = FALSE)
dir.create(out_dir, showWarnings = FALSE)

# WHY: every team figure uses the shared theme_project() so they look alike.
source("R/00_theme.R")

# ---- 1. Load data -----------------------------------------------------------
long   <- read_csv(file.path(data_dir, "netflix_long_v1.csv"), show_col_types = FALSE)
genres <- read_csv(file.path(data_dir, "genre_indicators_v1.csv"), show_col_types = FALSE)

# WHY: the six genres with the most total hours, the same six as C's
# genre-share figure, so the RQ2 lines match the EDA.
top_genres <- c("Drama", "Comedy", "Action", "Crime", "Adventure", "Romance")
g_cols <- paste0("genre_", top_genres)

# NOTE: 2023 H1 reports hours but no view counts, so it drops out; the model
# uses six periods (2023 H2 – 2026 H1), not seven.
# WHY: ages 0–10 cover ~76% of rows with views; much older catalog titles are
# a selected group that Netflix chose to keep licensing.
# NOTE: the inner join keeps only titles with IMDb genres; unmatched titles
# (more often TV and non-English) are excluded.
# WHY: log10(views) because views are heavily right-skewed.
dat <- long %>%
  filter(!is.na(views), views > 0,
         !is.na(title_age_years),
         title_age_years <= 10,
         content_type %in% c("Film", "TV")) %>%
  inner_join(genres %>% select(title_key, all_of(g_cols)), by = "title_key") %>%
  mutate(log_views = log10(views),
         age       = title_age_years,
         tv        = as.numeric(content_type == "TV"),
         global    = as.numeric(available_globally == "Yes"),
         original  = as.numeric(is_original),
         non_eng   = as.numeric(is_non_english))

cat("Rows:", nrow(dat), " Titles:", n_distinct(dat$title_key),
    " Periods:", paste(sort(unique(dat$period)), collapse = ", "), "\n")

# ---- 2. Explore log views vs. age -------------------------------------------
# WHY: check the shape of the age trend before modeling it as a straight line.
# NOTE: titles with only a release year get ages like 1.5, 2.5, ..., so
# one-year bins (not half-year) avoid a zigzag between the two age types.
age_bins <- dat %>%
  mutate(age_bin = pmin(floor(age), 9) + 0.5) %>%
  group_by(age_bin) %>%
  summarise(mean_log = mean(log_views), n = n(), .groups = "drop")

fig_explore <- ggplot(dat, aes(age, log_views)) +
  geom_point(alpha = 0.04, size = 0.4, colour = "grey40") +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE,
              colour = "#C8102E", linewidth = 0.9) +
  geom_line(data = age_bins, aes(age_bin, mean_log), colour = "black",
            linewidth = 0.7) +
  geom_point(data = age_bins, aes(age_bin, mean_log), colour = "black", size = 1.5) +
  scale_x_continuous(breaks = seq(0, 10, by = 2)) +
  labs(x = "Title age (years since release)",
       y = "log10(views per half-year)") +
  theme_project(base_size = 13)

# NOTE: black = mean log10(views) per year of age; red = straight-line fit.
# The decline is not linear: views drop steeply in the first ~2 years, then
# level off, so the single −10.6%/yr slope averages a fast early drop and a
# slow later decline (quantified in Section 7).
# [USED IN] Report: Appendix Figure A6 | Slides: — | Proposal: —
ggsave(file.path(fig_dir, "report_figA6_age_exploration.png"), fig_explore,
       width = 6.5, height = 3, dpi = 300, bg = "white")

# ---- 3. Fit models ----------------------------------------------------------
genre_terms <- paste(g_cols, collapse = " + ")

# WHY: age × genre interactions let each genre decline at its own rate;
# age × TV checks whether TV seasons fade differently from films.
# WHY: period dummies absorb differences between reporting periods.
f_full <- as.formula(paste0(
  "log_views ~ age * (", genre_terms, " + tv) + global + original + non_eng + factor(period)"))
m_full <- lm(f_full, data = dat)

# WHY: robustness check with one shared age slope and no interactions.
m_simple <- lm(as.formula(paste0(
  "log_views ~ age + ", genre_terms, " + tv + global + original + non_eng + factor(period)")),
  data = dat)

# WHY: titles recur across periods, so SEs are clustered by title.
V_cl  <- vcovCL(m_full, cluster = ~ title_key)
V_reg <- vcov(m_full)
V_cl_simple <- vcovCL(m_simple, cluster = ~ title_key)

# WHY: % change = (10^b − 1) × 100 because the response is log10(views).
pct <- function(b) (10^b - 1) * 100
lincom <- function(model, V, w) {             # w: named weights on coefficients
  b  <- coef(model)
  wv <- setNames(rep(0, length(b)), names(b)); wv[names(w)] <- w
  est <- sum(wv * b); se <- sqrt(drop(t(wv) %*% V %*% wv))
  c(est = est, se = se, pct = pct(est),
    lo = pct(est - 1.96 * se), hi = pct(est + 1.96 * se),
    p = 2 * pnorm(-abs(est / se)))
}

# WHY: with interactions, the plain `age` coefficient is the slope for the
# baseline group only; averaging over the sample's genre and TV mix gives the
# average decline per year (average marginal effect).
w_ame <- c(age = 1,
           setNames(colMeans(dat[g_cols]), paste0("age:", g_cols)),
           "age:tv" = mean(dat$tv))
ame_cl  <- lincom(m_full, V_cl,  w_ame)
ame_reg <- lincom(m_full, V_reg, w_ame)
simple  <- lincom(m_simple, V_cl_simple, c(age = 1))

# Per-genre slope: a title in only that genre, at the sample's TV share.
genre_slopes <- bind_rows(lapply(top_genres, function(g) {
  w <- c(age = 1, "age:tv" = mean(dat$tv)); w[paste0("age:genre_", g)] <- 1
  r <- lincom(m_full, V_cl, w)
  tibble(genre = g, pct_per_year = r["pct"], lo = r["lo"], hi = r["hi"])
})) %>% arrange(desc(pct_per_year))

int_terms <- c(paste0("age:", g_cols), "age:tv")
p_compare <- tibble(
  term  = int_terms,
  p_reg = coeftest(m_full, vcov. = V_reg)[int_terms, 4],
  p_cl  = coeftest(m_full, vcov. = V_cl)[int_terms, 4]
) %>% mutate(sig_reg = p_reg < .05, sig_cl = p_cl < .05)

# ---- 4. Results -------------------------------------------------------------
f1 <- function(x) sprintf("%.1f", x)
# [USED IN] Report: Sec 3.3 (average decline, 95% CI) | Slides: — | Proposal: —
cat("\n== Average % change in views per year of age (clustered SEs) ==\n")
cat(f1(ame_cl["pct"]), "% per year, 95% CI [", f1(ame_cl["lo"]), ",", f1(ame_cl["hi"]), "]\n")
cat("Regular SEs CI: [", f1(ame_reg["lo"]), ",", f1(ame_reg["hi"]), "]\n")
cat("Simple model (no interactions):", f1(simple["pct"]), "% per year, CI [",
    f1(simple["lo"]), ",", f1(simple["hi"]), "]\n")
cat("\n== Per-genre % change per year ==\n"); print(genre_slopes, n = Inf)
# [USED IN] Report: Sec 3.3 (significance sentence) | Slides: — | Proposal: —
cat("\n== Interaction p-values: regular vs clustered ==\n"); print(p_compare)
cat("\nClustered/regular SE ratio for age:",
    f1(sqrt(V_cl["age", "age"] / V_reg["age", "age"])), "\n")
# [USED IN] Report: Sec 3.3 (R², n) | Slides: — | Proposal: —
cat("R-squared:", sprintf("%.3f", summary(m_full)$r.squared), "\n")

# [USED IN] Report: Figure 4 labels and caption, Sec 3.3 | Slides: slide 4 headline and big number | Proposal: —
write_csv(genre_slopes, file.path(out_dir, "rq2_genre_slopes.csv"))
# [USED IN] Report: Sec 3.3 (significance sentence) | Slides: slide 4 method box | Proposal: —
capture.output(coeftest(m_full, vcov. = V_cl),
               file = file.path(out_dir, "rq2_model_clustered.txt"))

# ---- 5. Diagnostics ---------------------------------------------------------
# WHY: check linear-model assumptions (constant spread, roughly normal
# residuals) for the full model.
diag_df <- tibble(fitted = fitted(m_full), resid = resid(m_full))

p_rvf <- ggplot(diag_df, aes(fitted, resid)) +
  geom_point(alpha = 0.05, size = 0.4, colour = "grey40") +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_smooth(method = "gam", formula = y ~ s(x, bs = "cs"), se = FALSE,
              colour = "#C8102E", linewidth = 0.8) +
  labs(x = "Fitted log10(views)", y = "Residual") +
  theme_project(base_size = 13)

p_qq <- ggplot(diag_df, aes(sample = resid)) +
  stat_qq(alpha = 0.1, size = 0.4, colour = "grey40") +
  stat_qq_line(colour = "#C8102E") +
  labs(x = "Theoretical quantiles", y = "Sample quantiles") +
  theme_project(base_size = 13)

# NOTE: the smoothed residual trend stays near 0 across fitted values. The
# diagonal stripes come from Netflix rounding views to the nearest 100,000
# and omitting titles under 50,000 hours, so residuals have a floor. The QQ
# plot follows the line except for a short lower tail from that floor
# (residual skewness about 0.5). With ~48,700 rows and clustered SEs, this
# mild non-normality has little effect on the inference.
# [USED IN] Report: Sec 3.3 (diagnostics summary) | Slides: — | Proposal: —
ggsave(file.path(fig_dir, "rq2_diagnostics.png"), p_rvf + p_qq,
       width = 6.5, height = 3, dpi = 300, bg = "white")
cat("\nResidual SD:", sprintf("%.3f", sd(diag_df$resid)),
    " Skewness:", sprintf("%.2f", mean(scale(diag_df$resid)^3)), "\n")

# ---- 6. Figure: predicted views by title age --------------------------------
# WHY: show each genre's predicted decline for a single-genre title, with
# other covariates at their sample means (period effects averaged).
X <- model.matrix(m_full)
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

# NOTE: labels use a true minus sign (U+2212), matching the slide.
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
    scale_y_log10(breaks = c(1e5, 2e5, 3e5, 5e5, 7e5, 1e6),
                  labels = c("100K", "200K", "300K", "500K", "700K", "1M")) +
    scale_x_continuous(breaks = seq(0, 10, by = 2), limits = c(0, x_max),
                       expand = expansion(mult = c(0.01, 0))) +
    labs(x = "Title age (years since release)",
         y = "Predicted views (log scale)") +
    theme_project(base_size = base_size) +
    theme(legend.position = "none",
          axis.title.x = element_text(margin = margin(t = 8)),
          axis.title.y = element_text(margin = margin(r = 8)))
}

fig_slide <- make_fig(base_size = 11, label_size = 3.3, x_max = 14.5)
# [USED IN] Report: — | Slides: slide 4, Figure 5 | Proposal: —
ggsave(file.path(fig_dir, "slide_fig5_staying_power.png"), fig_slide,
       width = 5.3, height = 3, dpi = 300, bg = "white")

# WHY: the report prints this 3 in wide, so it is drawn at 4.5 × 3 in with
# 13 pt text; labels are shortened to "Genre −X.X%" to fit, and the caption
# says the numbers are per year.
fig_report <- make_fig(base_size = 13, label_size = 3.8, x_max = 16.4,
                       label_col = "label_short")
# [USED IN] Report: Figure 4, Sec 3.3 | Slides: — | Proposal: —
ggsave(file.path(fig_dir, "report_fig4_staying_power.png"), fig_report,
       width = 4.5, height = 3, dpi = 300, bg = "white")

cat("\nSaved figures to", fig_dir, "/ and tables to", out_dir, "/\n")

if (interactive()) print(fig_report)   # show the report figure in RStudio's Plots pane

# ---- 7. Robustness: two-piece age term ---------------------------------------
# WHY: the exploration plot shows a fast drop in years 0–2 and a slow decline
#      after, so check whether the genre ranking holds within each phase.
# [USED IN] Report: Sec 3.3 (two-piece sentence), Appendix Figure A6 caption
#           | Slides: slide 4 speaker notes

dat <- dat %>% mutate(age_early = pmin(age, 2), age_late = pmax(age - 2, 0))

f_pw <- as.formula(paste0(
  "log_views ~ (age_early + age_late) * (", genre_terms, " + tv) + ",
  "global + original + non_eng + factor(period)"))
m_pw <- lm(f_pw, data = dat)
V_pw <- vcovCL(m_pw, cluster = ~ title_key)

# Average % change per year in each phase
cat("\n== Two-piece model: average % change per year (clustered SEs) ==\n")
for (a in c("age_early", "age_late")) {
  w <- c(1, colMeans(dat[g_cols]), mean(dat$tv))
  names(w) <- c(a, paste0(a, ":", g_cols), paste0(a, ":tv"))
  r <- lincom(m_pw, V_pw, w)
  cat(a, ": ", sprintf("%.1f%% per year (95%% CI %.1f to %.1f)\n",
                       r[["pct"]], r[["lo"]], r[["hi"]]))
}

# Per-genre % change per year in each phase
pw_slopes <- bind_rows(lapply(top_genres, function(g) {
  bind_rows(lapply(c("age_early", "age_late"), function(a) {
    w <- c(1, mean(dat$tv), 1)
    names(w) <- c(a, paste0(a, ":tv"), paste0(a, ":genre_", g))
    r <- lincom(m_pw, V_pw, w)
    tibble(genre = g, phase = if (a == "age_early") "0-2 years" else "2-10 years",
           pct_per_year = r[["pct"]], ci_lower = r[["lo"]], ci_upper = r[["hi"]])
  }))
}))
cat("\n== Two-piece model: per-genre % change per year ==\n")
print(pw_slopes %>% arrange(phase, pct_per_year), n = Inf)
write_csv(pw_slopes, file.path(out_dir, "rq2_piecewise_slopes.csv"))

# NOTE: titles under 0.5 years old were only partly exposed in their period.
#       Check that the main result doesn't depend on them.
m_no_new <- update(m_full, data = filter(dat, age >= 0.5))
cat("\nAverage % change per year without titles under 0.5 years:",
    sprintf("%.1f%%\n", lincom(m_no_new, vcovCL(m_no_new, cluster = ~ title_key), w_ame)[["pct"]]))
