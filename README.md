# CardioRisk: Scalable Data Pipeline for Heart Disease Risk Analysis (R)

## Overview
CardioRisk is a modular, production-ready ETL and machine learning pipeline built in R to ingest, process, and analyze cardiovascular risk factors across ~300,000 healthcare records. Architected with strict data engineering principles, it guarantees deterministic execution, centralized configuration, and robust artifact generation.

## 🏗️ Architecture
The system abandons brittle, monolithic scripting in favor of a clean, decoupled, stage-based architecture:

*   **`src/heart_disease_pipeline.R`**: The single ETL orchestrator. Threads data between modules without harboring business logic.
*   **`src/config.R`**: The centralized, immutable configuration store. Drives paths, threshold parameters, schemas, and seeds.
*   **`src/data_pipeline.R`**: The Extract & Transform layer. Validates raw input schemas, enforces type constraints, and handles missingness safely.
*   **`src/eda.R`**: Diagnostic analysis module emitting reproducible visual artifacts decoupled from model training.
*   **`src/modeling.R`**: The feature selection and machine learning layer. Trains multiple classification models and deterministically isolates the champion model.
*   **`src/utils.R`**: Shared pipeline infrastructure enforcing structured `stderr` logging and robust file I/O operations.

## 🔄 Pipeline Flow
The data lifecycle adheres strictly to an Extract, Transform, Load (ETL) contract:

1.  **Extract**: Ingests raw CSV source data from disk into memory, failing fast if expected schemas or dimensions are violated.
2.  **Transform**: Applies strict factor encoding and resolves data quality issues without side effects.
3.  **Feature Engineering**: Uses Random Forest Gini impurity rankings to autonomously isolate top predictive features. Imputes numeric residual missingness dynamically.
4.  **Modeling**: Conducts a stratified 70/30 data split. Evaluates five distinct models across supervised and unsupervised paradigms.
5.  **Output (Load)**: Idempotently persists champion metrics (`.csv`) and evaluation charts (`.png`) to designated output directories.

## 🚀 Engineering Highlights
*   **Configuration-Driven Pipeline:** All hyperparameters, active schemas, and deterministic seeds are routed strictly through a central config object (`CFG`).
*   **Reproducibility Guarantee:** Determinism is enforced at every stochastic layer (decision trees, neural net initialization, distance clustering) via strictly managed `.Random.seed` injection.
*   **Defensive Design:** Explicit input guards ensure the pipeline fails quickly and safely if files are missing or inputs exhibit heavy missingness (>100% NA dropping).
*   **Headless Execution:** Designed for fully automated, silent execution across CLI and CI/CD environments.

## 💻 Tech Stack
*   **Language:** R
*   **Data Processing:** `tidyverse` (dplyr, tidyr, readr)
*   **Machine Learning:** `caret`, `randomForest`, `nnet`, `rpart`, `e1071`, `cluster`
*   **Evaluation & Logs:** `pROC`, `corrplot`, `ggplot2`

## 📊 Key Results
By automating feature extraction and efficiently traversing classifier architectures, the champion model (`Naive Bayes`) systematically achieved:
*   **Accuracy:** ~91% globally on the isolated test partition
*   **AUC Score:** ~0.81 (Area Under the Receiver Operating Characteristic Curve)

## 💾 Dataset

Dataset not included due to size. Download from:
https://www.kaggle.com/datasets/kamilpytlak/personal-key-indicators-of-heart-disease

Place it in:
`data/Heart_2020_cleaned.csv`

## ⚙️ How to Run

1. **Run the Orchestrator**
   Ensure the dataset is safely placed in `data/`, then execute the pipeline non-interactively from the terminal:
   ```bash
   Rscript src/heart_disease_pipeline.R
   ```

Structured, timestamped logs will emit to your console while model and plot artifacts are cleanly aggregated into the `outputs/` directory.
