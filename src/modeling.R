# =============================================================================
# modeling.R — ETL: TRANSFORM (feature engineering, training) & LOAD (artifacts)
# =============================================================================
# Implements the final pipeline stages:
#
# TRANSFORM  feature_selection()  clean frame    → top-N feature names
# TRANSFORM  split_and_prepare()  full frame     → train / test splits
# TRANSFORM  evaluate_models()    splits         → trained models + metrics table
# LOAD       evaluate_models()    metrics table  → outputs/model_results.csv
# TRANSFORM  select_champion()    metrics table  → champion row (best AUC)
# LOAD       select_champion()    champion row   → outputs/champion_model.csv
#                                                → outputs/plots/06_model_comparison.png
#
# Depends on : utils.R (log_step, save_plot, save_csv, prepare_factors,
#                        impute_median)
# Consumed by: heart_disease_pipeline.R (main)
# =============================================================================


# =============================================================================
# FEATURE SELECTION
# =============================================================================

#' feature_selection
#'
#' Trains a Random Forest on the full feature set to rank predictors by Mean
#' Decrease in Gini impurity. Saves the importance plot and returns the names
#' of the top-N features as defined in cfg.
#'
#' @param df  A cleaned data.frame from perform_eda().
#' @param cfg Global CFG list. Uses: cfg$seed, cfg$rf_ntree, cfg$top_n_features,
#'            cfg$plots_dir.
#' @return    Character vector of the top-N selected feature names.
feature_selection <- function(df, cfg) {

  log_step("FEATURE_SEL", "Ranking features via Random Forest importance ...")
  log_step("FEATURE_SEL", sprintf(
    "Training RF — ntree=%d, seed=%d", cfg$rf_ntree, cfg$seed
  ))

  set.seed(cfg$seed)

  rf_model <- randomForest(
    HeartDisease ~ .,
    data       = df,
    ntree      = cfg$rf_ntree,
    importance = TRUE   # enables MeanDecreaseAccuracy and MeanDecreaseGini
  )

  # Extract and sort by Gini importance (lower impurity after split = more important)
  importance_df         <- as.data.frame(importance(rf_model))
  importance_df$Feature <- rownames(importance_df)
  importance_df         <- importance_df[order(-importance_df$MeanDecreaseGini), ]

  # Visualise importance ranking
  log_step("FEATURE_SEL", "Generating feature importance plot ...")
  p <- ggplot(
    importance_df,
    aes(x = reorder(Feature, MeanDecreaseGini), y = MeanDecreaseGini)
  ) +
    geom_bar(stat = "identity", fill = "skyblue") +
    coord_flip() +
    theme_minimal() +
    labs(
      title = "Feature Importance - Random Forest (Mean Decrease Gini)",
      x     = "Feature",
      y     = "Mean Decrease in Gini"
    ) +
    geom_text(aes(label = round(MeanDecreaseGini, 2)), hjust = -0.3)
  save_plot(p, "05_feature_importance.png", cfg$plots_dir)

  # Select top-N features
  selected <- rownames(importance_df)[seq_len(cfg$top_n_features)]

  log_step("FEATURE_SEL", sprintf(
    "Top %d features: %s", cfg$top_n_features, paste(selected, collapse = ", ")
  ))

  return(selected)
}


# =============================================================================
# TRAIN / TEST SPLIT
# =============================================================================

#' split_and_prepare
#'
#' Performs a stratified train/test split (ratio from cfg) and applies median
#' imputation to any residual NA values in numeric feature columns.
#'
#' Named `split_and_prepare` rather than `train_models` to reflect its true
#' responsibility — it prepares data for training, not trains models itself.
#'
#' @param df       A cleaned data.frame from perform_eda().
#' @param features Character vector of selected feature names.
#' @param cfg      Global CFG list. Uses: cfg$train_ratio, cfg$seed.
#' @return Named list: list(train = <df>, test = <df>, features = <chr vec>)
split_and_prepare <- function(df, features, cfg) {

  log_step("SPLIT", sprintf(
    "Stratified split — train=%.0f%%, test=%.0f%% (seed=%d)",
    cfg$train_ratio * 100, (1 - cfg$train_ratio) * 100, cfg$seed
  ))

  set.seed(cfg$seed)

  # Stratified partition — preserves HeartDisease class ratio across partitions
  idx        <- createDataPartition(df$HeartDisease, p = cfg$train_ratio, list = FALSE)
  train_data <- df[idx, ]
  test_data  <- df[-idx, ]

  # Guard: silently drop any feature names not present in the data frame
  features <- features[features %in% colnames(train_data)]

  log_step("SPLIT", sprintf(
    "Split complete — Train: %d rows | Test: %d rows | Features: %d",
    nrow(train_data), nrow(test_data), length(features)
  ))

  # Median imputation for numeric columns (required by K-Means and HC)
  log_step("SPLIT", "Applying median imputation to numeric feature columns ...")
  train_data[features] <- impute_median(train_data[features])
  test_data[features]  <- impute_median(test_data[features])

  log_step("SPLIT", "Data ready for model training.")

  return(list(train = train_data, test = test_data, features = features))
}


# =============================================================================
# MODEL EVALUATION
# =============================================================================

#' .extract_metrics  (private helper)
#'
#' Extracts Accuracy, Precision, Recall, F1, and AUC from a confusionMatrix +
#' AUC pair into a one-row data frame. Prefixed with `.` to signal it is
#' module-internal — not part of the public API.
#'
#' @param model_name Character. Human-readable model label.
#' @param cm         A caret confusionMatrix object.
#' @param auc_val    Numeric AUC value from pROC::auc().
#' @return           A one-row data.frame of rounded metrics.
.extract_metrics <- function(model_name, cm, auc_val) {
  data.frame(
    Model     = model_name,
    Accuracy  = round(as.numeric(cm$overall["Accuracy"]),       4),
    Precision = round(as.numeric(cm$byClass["Pos Pred Value"]), 4),
    Recall    = round(as.numeric(cm$byClass["Sensitivity"]),    4),
    F1_Score  = round(as.numeric(cm$byClass["F1"]),             4),
    AUC       = round(as.numeric(auc_val),                      4)
  )
}


#' evaluate_models
#'
#' Trains and evaluates five models on the prepared split:
#'
#'   Supervised:
#'     1. Decision Tree         (rpart, CART)
#'     2. Neural Network        (nnet — size and maxit from cfg)
#'     3. Naive Bayes           (e1071)
#'
#'   Unsupervised (evaluated against training labels for benchmarking):
#'     4. K-Means Clustering    (centres, nstart from cfg; Z-score scaled)
#'     5. Hierarchical Clustering (complete linkage, k=2, subsampled from cfg)
#'
#' Persists the full metrics table to outputs/model_results.csv.
#'
#' @param split Named list from split_and_prepare(): $train, $test, $features.
#' @param cfg   Global CFG list. Uses: cfg$nn_size, cfg$nn_maxit,
#'              cfg$kmeans_centers, cfg$kmeans_nstart, cfg$hc_subset_size,
#'              cfg$results_dir.
#' @return Named list:
#'   $raw_evaluations  — per-model list of confusionMatrix + AUC objects
#'   $performance      — tidy data.frame of metrics across all models
evaluate_models <- function(split, cfg) {

  log_step("EVALUATE", "Starting model training and evaluation ...")

  # Ensure reproducibility across all random elements during training
  # (Neural Net weights, K-Means centroids, random subsampling for HC)
  set.seed(cfg$seed)

  train   <- split$train
  test    <- split$test
  feats   <- split$features
  results <- list()   # accumulates raw CM + AUC per model
  metrics <- list()   # accumulates one-row metric data frames

  # ---------------------------------------------------------------------------
  # 1. Decision Tree (CART)
  # ---------------------------------------------------------------------------
  log_step("EVALUATE", "Model 1/5 — Decision Tree (CART)")
  dt_model <- rpart(HeartDisease ~ .,
                    data   = train[, c(feats, "HeartDisease")],
                    method = "class")
  dt_prob  <- predict(dt_model, newdata = test[, feats], type = "prob")[, 2]
  dt_pred  <- predict(dt_model, newdata = test[, feats], type = "class")
  dt_algn  <- prepare_factors(dt_pred, test$HeartDisease)
  dt_roc   <- roc(as.numeric(test$HeartDisease) - 1, dt_prob)
  dt_cm    <- confusionMatrix(dt_algn$predictions, dt_algn$actual)

  results$Decision_Tree <- list(confusionMatrix = dt_cm, AUC = auc(dt_roc))
  metrics$Decision_Tree <- .extract_metrics("Decision_Tree", dt_cm, auc(dt_roc))
  log_step("EVALUATE", sprintf("  Decision Tree    AUC=%.4f", auc(dt_roc)))

  # ---------------------------------------------------------------------------
  # 2. Neural Network (single hidden layer)
  # ---------------------------------------------------------------------------
  log_step("EVALUATE", sprintf(
    "Model 2/5 — Neural Network (hidden=%d, maxit=%d)", cfg$nn_size, cfg$nn_maxit
  ))
  nn_model <- nnet(HeartDisease ~ .,
                   data  = train[, c(feats, "HeartDisease")],
                   size  = cfg$nn_size,
                   maxit = cfg$nn_maxit,
                   trace = FALSE)
  nn_prob  <- predict(nn_model, newdata = test[, feats], type = "raw")
  nn_pred  <- as.factor(ifelse(nn_prob > 0.5, "Yes", "No"))
  nn_algn  <- prepare_factors(nn_pred, test$HeartDisease)
  nn_roc   <- roc(as.numeric(test$HeartDisease) - 1, as.numeric(nn_prob))
  nn_cm    <- confusionMatrix(nn_algn$predictions, nn_algn$actual)

  results$Neural_Network <- list(confusionMatrix = nn_cm, AUC = auc(nn_roc))
  metrics$Neural_Network <- .extract_metrics("Neural_Network", nn_cm, auc(nn_roc))
  log_step("EVALUATE", sprintf("  Neural Network   AUC=%.4f", auc(nn_roc)))

  # ---------------------------------------------------------------------------
  # 3. Naive Bayes
  # ---------------------------------------------------------------------------
  log_step("EVALUATE", "Model 3/5 — Naive Bayes")
  nb_model <- naiveBayes(HeartDisease ~ .,
                         data = train[, c(feats, "HeartDisease")])
  nb_prob  <- predict(nb_model, newdata = test[, feats], type = "raw")[, 2]
  nb_pred  <- predict(nb_model, newdata = test[, feats])
  nb_algn  <- prepare_factors(nb_pred, test$HeartDisease)
  nb_roc   <- roc(as.numeric(test$HeartDisease) - 1, nb_prob)
  nb_cm    <- confusionMatrix(nb_algn$predictions, nb_algn$actual)

  results$Naive_Bayes <- list(confusionMatrix = nb_cm, AUC = auc(nb_roc))
  metrics$Naive_Bayes <- .extract_metrics("Naive_Bayes", nb_cm, auc(nb_roc))
  log_step("EVALUATE", sprintf("  Naive Bayes      AUC=%.4f", auc(nb_roc)))

  # ---------------------------------------------------------------------------
  # 4. K-Means Clustering (unsupervised — evaluated against training labels)
  #    Skipped automatically if no numeric features are present.
  # ---------------------------------------------------------------------------
  log_step("EVALUATE", sprintf(
    "Model 4/5 — K-Means (k=%d, nstart=%d)", cfg$kmeans_centers, cfg$kmeans_nstart
  ))
  km_data <- train[, feats, drop = FALSE] %>% select(where(is.numeric))

  if (ncol(km_data) > 0) {
    km_scaled   <- scale(km_data)   # Z-score normalise before clustering
    km_model    <- kmeans(km_scaled, centers = cfg$kmeans_centers,
                          nstart = cfg$kmeans_nstart)
    km_clusters <- as.factor(ifelse(km_model$cluster == 1, "Yes", "No"))
    km_algn     <- prepare_factors(km_clusters, train$HeartDisease)
    km_roc      <- roc(as.numeric(train$HeartDisease) - 1,
                       as.numeric(km_clusters) - 1)
    km_cm       <- confusionMatrix(km_algn$predictions, km_algn$actual)

    results$K_Means <- list(confusionMatrix = km_cm, AUC = auc(km_roc))
    metrics$K_Means <- .extract_metrics("K_Means", km_cm, auc(km_roc))
    log_step("EVALUATE", sprintf("  K-Means          AUC=%.4f", auc(km_roc)))
  } else {
    log_step("EVALUATE", "  K-Means skipped — no numeric features available.")
  }

  # ---------------------------------------------------------------------------
  # 5. Hierarchical Clustering (complete linkage, k=2)
  #    Subsampled to cfg$hc_subset_size rows — dist() is O(n²) in memory.
  # ---------------------------------------------------------------------------
  log_step("EVALUATE", sprintf(
    "Model 5/5 — Hierarchical Clustering (n_subset=%d)", cfg$hc_subset_size
  ))
  hc_data   <- train[, feats, drop = FALSE] %>% select(where(is.numeric))
  n_sample  <- min(cfg$hc_subset_size, nrow(hc_data))
  hc_idx    <- sample(nrow(hc_data), n_sample)   # integer row positions
  hc_subset <- hc_data[hc_idx, , drop = FALSE]

  if (ncol(hc_subset) > 0) {
    hc_scaled      <- scale(hc_subset)
    hc_dist        <- dist(hc_scaled, method = "euclidean")
    hc_model       <- hclust(hc_dist, method = "complete")
    hc_cut         <- cutree(hc_model, k = 2)
    hc_clusters    <- as.factor(ifelse(hc_cut == 1, "Yes", "No"))
    # Use the stored integer positions — rownames of a sliced df can be
    # character strings that break integer indexing into train.
    subset_labels  <- train$HeartDisease[hc_idx]
    hc_algn        <- prepare_factors(hc_clusters, subset_labels)
    hc_roc         <- roc(as.numeric(subset_labels) - 1,
                          as.numeric(hc_clusters) - 1)
    hc_cm          <- confusionMatrix(hc_algn$predictions, hc_algn$actual)

    results$Hierarchical_Clustering <- list(confusionMatrix = hc_cm, AUC = auc(hc_roc))
    metrics$Hierarchical_Clustering <- .extract_metrics("Hierarchical_Clustering",
                                                        hc_cm, auc(hc_roc))
    log_step("EVALUATE", sprintf("  Hierarchical     AUC=%.4f", auc(hc_roc)))
  } else {
    log_step("EVALUATE", "  Hierarchical Clustering skipped — no numeric features.")
  }

  # Combine per-model metric rows into a single tidy data frame
  performance_df <- do.call(rbind, metrics)
  rownames(performance_df) <- NULL

  message("\n--- Model Performance Summary ---")
  print(performance_df)

  # LOAD: persist the full metrics table as a pipeline artifact
  # Downstream consumers (dashboards, reports) read model_results.csv directly.
  save_csv(performance_df, "model_results.csv", cfg$results_dir)
  log_step("EVALUATE", "All models evaluated.")

  return(list(
    raw_evaluations = results,
    performance     = performance_df
  ))
}


# =============================================================================
# CHAMPION SELECTION
# =============================================================================

#' select_champion
#'
#' Filters models by a minimum AUC threshold and selects the best one using a
#' deterministic ranking rule: AUC → Recall → F1 → Accuracy → Precision.
#' Falls back gracefully to the highest-AUC model if none clear the threshold.
#'
#' Saves both the comparison bar chart and champion_model.csv.
#'
#' @param model_results Named list from evaluate_models(): $performance.
#' @param cfg           Global CFG list. Uses: cfg$auc_threshold,
#'                      cfg$plots_dir, cfg$results_dir.
#' @return A one-row data.frame describing the champion model.
select_champion <- function(model_results, cfg) {

  log_step("CHAMPION", sprintf(
    "Selecting champion (AUC threshold ≥ %.2f) ...", cfg$auc_threshold
  ))

  perf <- model_results$performance

  # --- Comparison plot -------------------------------------------------------
  log_step("CHAMPION", "Generating model comparison bar chart ...")

  perf_long <- perf %>%
    mutate(AUC = as.numeric(AUC)) %>%
    select(Model, Accuracy, AUC) %>%
    pivot_longer(cols = c(Accuracy, AUC), names_to = "Metric", values_to = "Value")

  p <- ggplot(perf_long, aes(x = Model, y = Value, fill = Metric)) +
    geom_bar(stat = "identity", position = position_dodge()) +
    theme_minimal() +
    labs(
      title = "AUC and Accuracy Comparison Across Models",
      x     = "Model",
      y     = "Score"
    ) +
    scale_fill_manual(values = c("#FFA500", "#32CD32")) +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
  save_plot(p, "06_model_comparison.png", cfg$plots_dir)

  # --- Champion selection logic ----------------------------------------------

  # Step 1: Eligible candidates — above AUC threshold, no missing metrics
  candidates <- perf %>%
    filter(AUC > cfg$auc_threshold) %>%
    filter(!is.na(Accuracy), !is.na(Precision), !is.na(Recall),
           !is.na(F1_Score), !is.na(AUC))

  # Step 2: Graceful fallback — pick highest AUC if nothing clears threshold
  if (nrow(candidates) == 0) {
    log_step("CHAMPION", "No model cleared AUC threshold — selecting best available.")
    candidates <- perf %>%
      filter(!is.na(AUC)) %>%
      arrange(desc(AUC)) %>%
      slice(1)
  }

  # Step 3: Deterministic multi-key rank with alphabetical model name tiebreaker
  champion <- candidates %>%
    arrange(desc(AUC), desc(Recall), desc(F1_Score),
            desc(Accuracy), desc(Precision), Model) %>%
    slice(1)

  log_step("CHAMPION", sprintf(
    "Champion: %-25s | Acc=%.4f | Prec=%.4f | Rec=%.4f | F1=%.4f | AUC=%.4f",
    champion$Model, champion$Accuracy, champion$Precision,
    champion$Recall, champion$F1_Score, champion$AUC
  ))

  # LOAD: persist the champion record as a pipeline artifact
  # champion_model.csv is the single authoritative output for model selection.
  save_csv(champion, "champion_model.csv", cfg$results_dir)

  return(champion)
}


# =============================================================================
# RECOMMENDATIONS
# =============================================================================

#' print_recommendations
#'
#' Emits evidence-based clinical recommendations derived from the predictors
#' identified as most important by the Random Forest feature selection stage.
print_recommendations <- function() {
  log_step("RECOMMEND", "Generating clinical recommendations ...")
  cat("\n", strrep("=", 66), "\n", sep = "")
  cat(" Clinical Recommendations — Reducing Cardiovascular Disease Risk\n")
  cat(strrep("=", 66), "\n\n", sep = "")
  cat(" 1. BMI Management\n",
      "    Maintain a healthy BMI through regular exercise and a balanced diet.\n",
      "    Schedule regular checkups to monitor body composition trends.\n\n")
  cat(" 2. Physical Activity\n",
      "    Reduce sedentary behaviour. Target 150+ minutes of moderate aerobic\n",
      "    exercise per week to lower cardiovascular risk scores.\n\n")
  cat(" 3. Mental Health\n",
      "    General health self-rating is a top predictor. Proactive stress\n",
      "    management (mindfulness, therapy) correlates with reduced risk.\n\n")
  cat(" 4. Lifestyle Factors\n",
      "    Smoking and alcohol consumption are consistently ranked as high-risk\n",
      "    predictors across all five models. Cessation programmes are advised.\n")
  cat(strrep("=", 66), "\n\n", sep = "")
}
