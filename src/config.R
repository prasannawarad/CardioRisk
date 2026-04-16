# =============================================================================
# config.R — Central Pipeline Configuration
# =============================================================================
# All runtime parameters are defined here as a single immutable list (CFG).
# To change a path, threshold, or hyperparameter — edit ONLY this file.
# No other module contains hard-coded values.
# =============================================================================

CFG <- list(

  # ---------------------------------------------------------------------------
  # Paths — all other modules resolve I/O through these keys
  # ---------------------------------------------------------------------------
  data_path   = normalizePath(file.path(.src_dir, "../data/Heart_2020_cleaned.csv"),
                              mustWork = FALSE),
  results_dir = normalizePath(file.path(.src_dir, "../outputs"),
                              mustWork = FALSE),
  plots_dir   = normalizePath(file.path(.src_dir, "../outputs/plots"),
                              mustWork = FALSE),

  # ---------------------------------------------------------------------------
  # Verbosity — set TRUE to print head/summary/str after data load
  # ---------------------------------------------------------------------------
  verbose = FALSE,

  # ---------------------------------------------------------------------------
  # Reproducibility
  # ---------------------------------------------------------------------------
  seed = 123,

  # ---------------------------------------------------------------------------
  # Data split
  # ---------------------------------------------------------------------------
  train_ratio = 0.70,      # Proportion of records allocated to training set

  # ---------------------------------------------------------------------------
  # Feature selection (Random Forest importance)
  # ---------------------------------------------------------------------------
  top_n_features = 7,      # Number of top Gini-ranked features to retain
  rf_ntree       = 100,    # Number of trees in the importance RF

  # ---------------------------------------------------------------------------
  # Model hyperparameters
  # ---------------------------------------------------------------------------
  nn_size        = 5,      # Hidden nodes in the nnet neural network
  nn_maxit       = 200,    # Max training iterations for nnet
  kmeans_centers = 2,      # Number of cluster centres for K-Means
  kmeans_nstart  = 20,     # Random restarts for K-Means stability
  hc_subset_size = 5000,   # Max rows passed to hierarchical clustering (O(n²))

  # ---------------------------------------------------------------------------
  # Champion selection
  # ---------------------------------------------------------------------------
  auc_threshold = 0.60,    # Minimum AUC a model must achieve to be considered

  # ---------------------------------------------------------------------------
  # Schema — columns to encode as factors during preprocessing
  # ---------------------------------------------------------------------------
  categorical_vars = c(
    "HeartDisease", "Smoking", "AlcoholDrinking", "Stroke",
    "DiffWalking", "Sex", "AgeCategory", "Race", "Diabetic",
    "PhysicalActivity", "GenHealth", "Asthma", "KidneyDisease", "SkinCancer"
  )
)
