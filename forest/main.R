library(ranger)
library(dplyr)
library(here)
library(readr)
library(pROC)


patient_data <- readRDS(here("data", "clean", "patients_clean.rds"))

folds <- read_csv(here("data", "clean", "cv_folds.csv"))

# apply the folds to the model data.
model_data <- patient_data |>
  left_join(folds, by = "patient_id") |>
  filter(complete_case) |>
  mutate(
    deceased = factor(
      deceased,
      levels = c(0, 1),
      labels = c("Living", "Deceased")
    )
  )
  
# load the feature sets
source(here("scripts", "feature_sets.R"))

# individual files for forest
source(here("forest", "01_baseline.R"))
source(here("forest", "02_early_response.R"))
source(here("forest", "03_combined.R"))

# Evaluation function
source(here("forest", "04_evaluation.R"))

baseline_metrics <- evaluate_model(
  baseline_results$actual,
  baseline_results$probabilities
)

early_metrics <- evaluate_model(
  early_results$actual,
  early_results$probabilities
)

combined_metrics <- evaluate_model(
  combined_results$actual,
  combined_results$probabilities
)

# Metrics summary, [row names]
final_table <- dplyr::bind_rows(
  Baseline = baseline_metrics,
  Early_Response = early_metrics,
  Combined = combined_metrics,
  .id = "Model"
)

print(final_table)


