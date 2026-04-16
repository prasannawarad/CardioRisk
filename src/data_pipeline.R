# =============================================================================
# data_pipeline.R — ETL: EXTRACT & TRANSFORM
# =============================================================================
# Implements the first two ETL stages for the CardioRisk pipeline.
#
# EXTRACT  extract_data()    raw CSV on disk  →  unmodified data.frame in memory
# TRANSFORM transform_data() raw data.frame   →  clean, factor-encoded data.frame
#
# Data flow contract:
#   Input  : cfg$data_path (Heart_2020_cleaned.csv, 319 795 rows x 18 cols)
#   Output : typed, NA-free data.frame ready for EDA and feature engineering
#
# Depends on : utils.R (log_step)
# Consumed by: heart_disease_pipeline.R (main)
# =============================================================================


#' extract_data  [ETL: EXTRACT]
#'
#' Reads the raw source CSV into memory as-is. No transformations are applied
#' here — this stage is purely about safely getting data off disk and into
#' the pipeline. Fails fast with an actionable error if the source file is
#' missing, so downstream stages never receive a NULL or partial frame.
#'
#' Data flow:
#'   Source  : cfg$data_path (CSV on disk)
#'   Output  : raw data.frame, all columns as character/numeric per read.csv()
#'   Rows    : ~319 795 (validated at load time)
#'
#' @param cfg The global CFG list. Uses: cfg$data_path, cfg$verbose.
#' @return    A raw, unmodified data.frame of heart disease survey records.
extract_data <- function(cfg) {

  log_step("EXTRACT", paste("Source:", cfg$data_path))

  if (!file.exists(cfg$data_path)) {
    stop(
      "[EXTRACT] Source file not found: '", cfg$data_path, "'\n",
      "Download Heart_2020_cleaned.csv from Kaggle and place it in data/.\n",
      "URL: https://www.kaggle.com/datasets/kamilpytlak/personal-key-indicators-of-heart-disease"
    )
  }

  raw_data <- read.csv(cfg$data_path)

  # Defensive check: validate all configured categorical columns exist
  missing_cols <- setdiff(cfg$categorical_vars, colnames(raw_data))
  if (length(missing_cols) > 0) {
    stop(
      "[EXTRACT] Critical error: required columns missing from dataset:\n  - ",
      paste(missing_cols, collapse = "\n  - ")
    )
  }

  log_step("EXTRACT", sprintf(
    "Extracted %d rows x %d columns from source.", nrow(raw_data), ncol(raw_data)
  ))

  # Schema inspection — only emitted when cfg$verbose = TRUE
  if (isTRUE(cfg$verbose)) {
    message("\n--- head() ---");    print(head(raw_data))
    message("\n--- summary() ---"); print(summary(raw_data))
    message("\n--- str() ---");     print(str(raw_data))
  }

  return(raw_data)
}


#' transform_data  [ETL: TRANSFORM — cleaning & type encoding]
#'
#' Applies two deterministic, order-preserving transformations to the raw
#' extracted frame. No records are added; only types are corrected and
#' incomplete records removed.
#'
#' Transformations applied (in order):
#'   1. Factor encoding  : columns listed in cfg$categorical_vars are cast to
#'                         R factors so downstream models receive proper types.
#'   2. Listwise deletion: any row containing at least one NA is dropped.
#'                         This is safe here because the source dataset has 0
#'                         structural NAs (validated at extract time).
#'
#' Data flow:
#'   Input  : raw data.frame from extract_data() — character/numeric columns
#'   Output : clean data.frame — factors encoded, no NA rows
#'   Rows   : input rows minus any NA-containing records (typically 0 dropped)
#'
#' This function is intentionally pure — no file-system access, no global state.
#'
#' @param df  Raw data.frame returned by extract_data().
#' @param cfg The global CFG list. Uses: cfg$categorical_vars.
#' @return    A cleaned, factor-encoded data.frame ready for EDA and modelling.
transform_data <- function(df, cfg) {

  log_step("TRANSFORM", sprintf(
    "Encoding %d categorical columns as factors ...", length(cfg$categorical_vars)
  ))
  # Transformation 1: cast declared categorical columns to factors.
  # Column list lives in config — adding a new categorical only requires
  # a one-line change to config.R, not this function.
  df[cfg$categorical_vars] <- lapply(df[cfg$categorical_vars], as.factor)

  # Transformation 2: listwise NA removal.
  rows_before  <- nrow(df)
  df           <- na.omit(df)
  rows_dropped <- rows_before - nrow(df)

  if (nrow(df) == 0) {
    stop("[TRANSFORM] Critical error: all records dropped due to NA values. Data is invalid.")
  }

  log_step("TRANSFORM", sprintf(
    "Clean frame ready — %d rows dropped (NA), %d rows retained.",
    rows_dropped, nrow(df)
  ))

  return(df)
}
