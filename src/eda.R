# =============================================================================
# eda.R — Exploratory Data Analysis
# =============================================================================
# Responsibility: produce diagnostic visualisations from the clean data frame.
# Depends on   : utils.R (log_step, save_plot)
# Consumed by  : heart_disease_pipeline.R (main)
#
# Contract:
#   - Input  : cleaned data.frame from preprocess_data()
#   - Output : same data.frame, unchanged (side-effect: 4 PNGs written to disk)
#   - Internal-only columns (AgeNumeric, AgeBucket) are created and stripped
#     within this module — they never escape to downstream stages.
# =============================================================================


#' perform_eda
#'
#' Generates four diagnostic plots, persists each as a numbered PNG, and
#' returns the data frame exactly as received. Downstream modules are
#' completely unaffected by this stage's internal temporary columns.
#'
#' Plots produced:
#'   01_age_disease_proportion.png  — stacked bar: disease rate by age group
#'   02_bmi_distribution.png        — density: BMI split by disease status
#'   03_physical_health_boxplot.png — box plot: physical health days vs status
#'   04_age_genhealth_trend.png     — line chart: disease % by age bucket × health rating
#'
#' @param df  A cleaned data.frame from preprocess_data().
#' @param cfg The global CFG list. Uses: cfg$plots_dir.
#' @return    The original data.frame, unchanged.
perform_eda <- function(df, cfg) {

  log_step("EDA", "Starting exploratory data analysis ...")

  # --- Plot 1: Heart disease proportion by age category ----------------------
  log_step("EDA", "Plot 1/4 — Heart disease proportion by age category")
  p1 <- ggplot(df, aes(x = AgeCategory, fill = HeartDisease)) +
    geom_bar(position = "fill") +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
    labs(
      title = "Heart Disease Proportion by Age Category",
      x     = "Age Category",
      y     = "Proportion of Heart Disease"
    ) +
    scale_y_continuous(labels = percent_format()) +
    scale_fill_manual(values = c("#87CEEB", "#FF6347"))
  save_plot(p1, "01_age_disease_proportion.png", cfg$plots_dir)

  # --- Plot 2: BMI density by heart disease status ---------------------------
  log_step("EDA", "Plot 2/4 — BMI distribution by heart disease status")
  p2 <- ggplot(df, aes(x = BMI, fill = HeartDisease)) +
    geom_density(alpha = 0.5) +
    theme_minimal() +
    labs(
      title = "BMI Distribution by Heart Disease Status",
      x     = "BMI",
      y     = "Density"
    ) +
    scale_fill_manual(values = c("#FFD700", "#8A2BE2"))
  save_plot(p2, "02_bmi_distribution.png", cfg$plots_dir)

  # --- Plot 3: Physical health days box plot ---------------------------------
  log_step("EDA", "Plot 3/4 — Physical health days by heart disease status")
  p3 <- ggplot(df, aes(x = HeartDisease, y = PhysicalHealth, fill = HeartDisease)) +
    geom_boxplot() +
    theme_minimal() +
    labs(
      title = "Physical Health Days by Heart Disease Status",
      x     = "Heart Disease Status",
      y     = "Number of Physical Health Days"
    ) +
    scale_fill_manual(values = c("#20B2AA", "#DC143C"))
  save_plot(p3, "03_physical_health_boxplot.png", cfg$plots_dir)

  # --- Plot 4: Disease trend across age buckets x general health -------------
  log_step("EDA", "Plot 4/4 — Heart disease trend by age bucket and general health")

  # Convert AgeCategory factor to numeric age (lower bound of range).
  # Strategy: replace "80 or older" -> "80" first so sub("-.*") always yields
  # a pure integer string. This avoids the "NAs introduced by coercion" warning
  # that fires when as.numeric() sees "or" in the "80 or older" string.
  age_str       <- as.character(df$AgeCategory)
  age_str       <- sub("^80 or older$", "80", age_str, ignore.case = TRUE)
  df$AgeNumeric <- as.numeric(sub("-.*", "", age_str))  # "55-59" -> 55

  # Bin into four clinically meaningful age groups for trend readability
  df$AgeBucket <- cut(
    df$AgeNumeric,
    breaks = c(20, 40, 60, 80, Inf),
    labels = c("20-39", "40-59", "60-79", "80+"),
    right  = FALSE
  )

  summary_clean <- df %>%
    group_by(AgeBucket, GenHealth) %>%
    summarise(
      HeartDisease_Proportion = mean(HeartDisease == "Yes") * 100,
      .groups = "drop"
    ) %>%
    filter(
      !is.na(HeartDisease_Proportion),
      !is.na(GenHealth),
      !is.na(AgeBucket)
    )

  p4 <- ggplot(
    summary_clean,
    aes(x = AgeBucket, y = HeartDisease_Proportion,
        group = GenHealth, color = GenHealth)
  ) +
    geom_line() +
    geom_point() +
    geom_text(aes(label = sprintf("%.1f%%", HeartDisease_Proportion)), vjust = -0.5) +
    labs(
      title = "Heart Disease Trend by Age Bucket and General Health",
      x     = "Age Bucket",
      y     = "Percentage with Heart Disease"
    ) +
    scale_color_manual(values = c("blue", "green", "yellow", "red", "purple")) +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
  save_plot(p4, "04_age_genhealth_trend.png", cfg$plots_dir)

  # Strip the temporary helper columns — they must not leak into downstream stages
  df <- df[, !(colnames(df) %in% c("AgeNumeric", "AgeBucket"))]

  log_step("EDA", "EDA complete — 4 plots saved.")
  return(df)
}
