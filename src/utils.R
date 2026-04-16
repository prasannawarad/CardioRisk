# =============================================================================
# utils.R — Pipeline Infrastructure & Artifact I/O
# =============================================================================
# Stateless helpers consumed by every ETL stage.
# Responsibilities:
#   LOGGING  : structured, timestamped log_step() for all pipeline stages
#   ARTIFACTS: save_plot() / save_csv() — the LOAD layer's write primitives
#   SETUP    : init_artifact_store() — creates artifact directories once at startup
#   DATA     : prepare_factors(), impute_median() — shared transform utilities
# =============================================================================


#' log_step
#'
#' Emits a timestamped, structured log line to stderr. Format mirrors
#' Python's logging module for consistency with log aggregation tools
#' (e.g. CloudWatch, Datadog, grep).
#'
#' @param step Character. Module identifier tag  (e.g. "LOAD", "TRAIN").
#' @param msg  Character. Human-readable message for this log event.
#'
#' Output format:
#'   [2024-01-15 10:23:01] [LOAD        ] Loading data from: ../data/...
log_step <- function(step, msg) {
  ts <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  message(sprintf("[%s] [%-12s] %s", ts, toupper(step), msg))
}


#' save_plot  [LOAD — visual artifact writer]
#'
#' Writes a ggplot object to disk as a numbered PNG pipeline artifact.
#' All EDA and model plots are persisted here — callers never call ggsave()
#' directly. Centralising I/O means dpi, dimensions, and log format are
#' consistent across every artifact the pipeline emits.
#'
#' @param plot_obj  A ggplot object to persist.
#' @param filename  Character. PNG filename (no directory prefix).
#' @param plots_dir Character. Artifact directory (CFG$plots_dir).
#' @param width     Numeric. Width in inches (default: 10).
#' @param height    Numeric. Height in inches (default: 6).
#' @param dpi       Integer. Resolution (default: 150).
#' @return          Invisibly returns the canonical artifact path.
save_plot <- function(plot_obj, filename, plots_dir,
                      width = 10, height = 6, dpi = 150) {
  out_path <- file.path(plots_dir, filename)
  ggsave(out_path, plot = plot_obj, width = width, height = height, dpi = dpi)
  log_step("IO", paste("Artifact written ->", normalizePath(out_path, mustWork = FALSE)))
  invisible(out_path)
}


#' save_csv  [LOAD — tabular artifact writer]
#'
#' Writes a data frame to disk as a CSV pipeline artifact.
#' Used to persist model_results.csv and champion_model.csv — the two
#' structured outputs that downstream consumers (dashboards, reports) read.
#' Enforces row.names = FALSE so CSVs are always clean for re-ingestion.
#'
#' @param df       A data.frame to persist as a tabular artifact.
#' @param filename Character. CSV filename (no directory prefix).
#' @param dir      Character. Artifact directory (CFG$results_dir).
#' @return         Invisibly returns the canonical artifact path.
save_csv <- function(df, filename, dir) {
  out_path <- file.path(dir, filename)
  write.csv(df, out_path, row.names = FALSE)
  log_step("IO", paste("Artifact written ->", normalizePath(out_path, mustWork = FALSE)))
  invisible(out_path)
}


#' prepare_factors
#'
#' Aligns factor levels between a prediction vector and the ground-truth
#' vector so caret::confusionMatrix() never errors on mismatched levels.
#'
#' @param predictions Factor vector of model predictions.
#' @param actual      Factor vector of ground-truth labels.
#' @return Named list: list(predictions = <factor>, actual = <factor>)
prepare_factors <- function(predictions, actual) {
  all_levels  <- unique(c(levels(predictions), levels(actual)))
  predictions <- factor(as.character(predictions), levels = all_levels)
  actual      <- factor(as.character(actual),      levels = all_levels)
  list(predictions = predictions, actual = actual)
}


#' impute_median
#'
#' Replaces NA values in all numeric columns with the column median.
#' Required for distance-based algorithms (K-Means, hierarchical clustering)
#' that cannot handle missingness directly.
#'
#' @param df A data.frame (typically a feature-column subset).
#' @return   The same data.frame with NAs replaced.
impute_median <- function(df) {
  df %>%
    mutate(across(where(is.numeric),
                  ~ ifelse(is.na(.), median(., na.rm = TRUE), .)))
}


#' init_artifact_store  [SETUP — artifact directory initialisation]
#'
#' Creates the artifact store directories (results/, plots/) before any LOAD
#' step is attempted. Must be called once at pipeline startup — all save_plot()
#' and save_csv() calls assume these directories already exist.
#'
#' Idempotent: safe to call on repeated runs (showWarnings = FALSE suppresses
#' "directory already exists" noise).
#'
#' Artifact store layout:
#'   CFG$results_dir/          <- tabular artifacts (CSV outputs)
#'   CFG$plots_dir/            <- visual artifacts  (PNG plots)
#'
#' @param cfg The global CFG list from config.R.
init_artifact_store <- function(cfg) {
  dir.create(cfg$results_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(cfg$plots_dir,   recursive = TRUE, showWarnings = FALSE)
  log_step("SETUP", sprintf(
    "Artifact store ready — results: %s | plots: %s",
    cfg$results_dir, cfg$plots_dir
  ))
}
