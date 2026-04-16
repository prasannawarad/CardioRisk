# =============================================================================
# heart_disease_pipeline.R — ETL Pipeline Entry Point
# =============================================================================
# Single entry point for the CardioRisk data engineering pipeline.
#
# Pipeline phases:
#   EXTRACT   : load raw survey CSV from disk into memory
#   TRANSFORM : clean, encode, analyse, select features, train models
#   LOAD      : write all pipeline artifacts (plots, CSVs) to outputs/
#
# This file:
#   1. Loads all required R packages
#   2. Sources the four pipeline modules (config, utils, data_pipeline,
#      eda, modeling)
#   3. Defines main() — the single ETL orchestration function
#   4. Auto-invokes main() when executed non-interactively (Rscript / CI)
#
# Usage:
#   RStudio  : source("src/heart_disease_pipeline.R"); main()
#   Terminal : Rscript src/heart_disease_pipeline.R
# =============================================================================


# =============================================================================
# LIBRARIES
# =============================================================================

library(tidyverse)    # dplyr, ggplot2, tidyr, scales, readr
library(caret)        # createDataPartition, confusionMatrix
library(nnet)         # nnet() — single hidden-layer neural network
library(e1071)        # naiveBayes()
library(corrplot)     # correlation matrix visualisation
library(gridExtra)    # multi-plot grid layouts
library(pROC)         # roc(), auc()
library(scales)       # percent_format()
library(rpart)        # rpart() — CART decision tree
library(cluster)      # kmeans()
library(randomForest) # randomForest(), importance()
library(dendextend)   # dendrogram styling for hierarchical clustering


# =============================================================================
# MODULE IMPORTS
# =============================================================================
# Resolve the directory this script lives in so source() calls work regardless
# of the working directory the user runs from.

.src_dir <- tryCatch({
  args <- commandArgs(trailingOnly = FALSE)
  f    <- sub("--file=", "", args[grep("--file=", args)])
  if (length(f) == 1L) dirname(normalizePath(f)) else getwd()
}, error = function(e) getwd())

source(file.path(.src_dir, "config.R"))        # CFG — all runtime parameters
source(file.path(.src_dir, "utils.R"))         # log_step, save_plot, save_csv,
                                               # init_artifact_store
source(file.path(.src_dir, "data_pipeline.R")) # extract_data, transform_data
source(file.path(.src_dir, "eda.R"))           # perform_eda
source(file.path(.src_dir, "modeling.R"))      # feature_selection, split_and_prepare,
                                               # evaluate_models, select_champion,
                                               # print_recommendations


# =============================================================================
# MAIN — PIPELINE ORCHESTRATOR
# =============================================================================

#' main
#'
#' ETL orchestrator for the CardioRisk heart disease risk analysis pipeline.
#' Calls each module function in strict sequence, threading return values
#' between stages. All configuration is driven by CFG (config.R) —
#' main() itself contains no hard-coded values.
#'
#' ETL phases and stage order:
#'
#'   -- SETUP ---------------------------------------------------------------
#'   init_artifact_store()   Create outputs/ and outputs/plots/ directories
#'
#'   -- EXTRACT -------------------------------------------------------------
#'   extract_data()          Read raw CSV from disk → unmodified data.frame
#'
#'   -- TRANSFORM -----------------------------------------------------------
#'   transform_data()        Factor encoding + NA removal → clean frame
#'   perform_eda()           Derive 4 diagnostic plots  → plots written (LOAD)
#'   feature_selection()     RF importance ranking      → top-N feature names
#'   split_and_prepare()     Stratified split           → train / test sets
#'   evaluate_models()       Train models + metrics     → performance table
#'
#'   -- LOAD ----------------------------------------------------------------
#'   evaluate_models()       → outputs/model_results.csv
#'   select_champion()       → outputs/champion_model.csv
#'                           → outputs/plots/06_model_comparison.png
#'   print_recommendations() → clinical summary to stdout
#'
#' @param cfg List. Configuration object (default: CFG from config.R).
#'            Override individual keys for experimentation, e.g.:
#'              main(modifyList(CFG, list(top_n_features = 10)))
#' @return Invisibly: list(model_results = <list>, champion = <data.frame>)
main <- function(cfg = CFG) {

  t_start <- Sys.time()

  # ---- Pipeline banner --------------------------------------------------------
  message(strrep("=", 66))
  log_step("PIPELINE", "CardioRisk — Heart Disease Risk ETL Pipeline")
  log_step("PIPELINE", paste("Run started at:", format(t_start, "%Y-%m-%d %H:%M:%S")))
  message(strrep("=", 66))

  # ==================== SETUP ==================================================
  # Initialise the artifact store before any I/O is attempted.
  init_artifact_store(cfg)

  # ==================== EXTRACT ================================================
  # Stage 1: Read raw CSV from disk. No transformations applied.
  log_step("EXTRACT", "Phase 1/3 — EXTRACT: reading source data")
  raw_data <- extract_data(cfg)

  # ==================== TRANSFORM ==============================================
  log_step("TRANSFORM", "Phase 2/3 — TRANSFORM: cleaning, analysis, modelling")

  # Stage 2: Encode types and remove NA rows — produces the canonical clean frame.
  clean_data <- transform_data(raw_data, cfg)

  # Stage 3: EDA — derives diagnostic plots as pipeline artifacts (LOAD side-effect).
  clean_data <- perform_eda(clean_data, cfg)

  # Stage 4: Feature engineering — RF importance ranking → top-N feature names.
  features <- feature_selection(clean_data, cfg)

  # Stage 5: Stratified split + median imputation — produces train/test sets.
  split <- split_and_prepare(clean_data, features, cfg)

  # Stage 6: Train models, compute metrics — emits model_results.csv (LOAD).
  model_results <- evaluate_models(split, cfg)

  # ==================== LOAD ===================================================
  log_step("LOAD", "Phase 3/3 — LOAD: writing pipeline artifacts")

  # Stage 7: Select champion model — emits champion_model.csv + comparison plot.
  champion <- select_champion(model_results, cfg)

  # Stage 8: Emit clinical recommendations to stdout.
  print_recommendations()

  # ---- Completion banner ------------------------------------------------------
  elapsed <- round(as.numeric(difftime(Sys.time(), t_start, units = "secs")), 1)
  message(strrep("=", 66))
  log_step("PIPELINE", sprintf("ETL pipeline complete in %.1f seconds.", elapsed))
  log_step("PIPELINE", paste("Artifacts →", normalizePath(cfg$results_dir, mustWork = FALSE)))
  log_step("PIPELINE", paste("Plots     →", normalizePath(cfg$plots_dir,   mustWork = FALSE)))
  message(strrep("=", 66))

  return(invisible(list(
    model_results = model_results,
    champion      = champion
  )))
}


# =============================================================================
# AUTO-RUN (non-interactive / Rscript / CI mode)
# =============================================================================
if (!interactive()) {
  main()
}
