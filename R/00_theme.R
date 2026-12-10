# ==============================================================================
# Team 22 — Content Characteristics, Popularity, and Staying Power in
#           Netflix Viewership, 2023–2026
# File:     R/00_theme.R
# Author:   Shun Chiba (Member C)
# Purpose:  Shared ggplot theme, genre colours, and figure-saving function so
#           every team figure looks the same.
# Inputs:   none
# Outputs:  none (defines theme_project(), genre_palette, save_project())
# Run after: nothing. Sourced at the top of 03, 04, and 05.
# Packages: ggplot2
# Data version: v1        Last updated: 2026-12-09
# ==============================================================================

library(ggplot2)

# ---- 1. Theme ----------------------------------------------------------------
theme_project <- function(base_size = 11) {
  theme_minimal(base_size = base_size, base_family = "sans") +
    theme(
      plot.title.position = "plot",
      plot.title    = element_text(face = "bold", size = rel(1.35), colour = "#14293C"),
      plot.subtitle = element_text(colour = "#41586B", margin = margin(b = 9)),
      axis.title    = element_text(colour = "#283445"),
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(colour = "#E8EDF2", linewidth = .35),
      strip.text    = element_text(face = "bold"),
      legend.position = "bottom"
    )
}

# ---- 2. Genre colours --------------------------------------------------------
# WHY: one fixed colour per genre, so a genre has the same colour in every figure.
genre_palette <- c(
  "Action" = "#009E73", "Adventure" = "#627C22", "Animation" = "#4387A4",
  "Biography" = "#ffbb78", "Comedy" = "#D55E00", "Crime" = "#7A5195",
  "Documentary" = "#d62728", "Drama" = "#0072B2", "Family" = "#9467bd",
  "Fantasy" = "#c5b0d5", "Game-Show" = "#8c564b", "History" = "#c49c94",
  "Horror" = "#e377c2", "Music" = "#f7b6d2", "Musical" = "#7f7f7f",
  "Mystery" = "#c7c7c7", "Other" = "#70757A", "Reality-TV" = "#dbdb8d",
  "Romance" = "#A6366A", "Sci-Fi" = "#9edae5", "Sport" = "#1f77b4",
  "Thriller" = "#aec7e8", "War" = "#ff7f0e"
)

# ---- 3. Saving figures -------------------------------------------------------
# WHY: 300 dpi on a white background so figures print sharply in the report.
save_project <- function(path, plot, width = 7, height = 4.5) {
  ggsave(path, plot, width = width, height = height, units = "in",
         dpi = 300, bg = "white")
}
