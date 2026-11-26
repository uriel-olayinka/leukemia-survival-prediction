library(ranger)
library(dplyr)
library(here)
library(readr)

patient_data <- readRDS(here("leukemia-survival-prediction/data", "clean", "patients_clean.rds"))

folds <- read_csv(here("leukemia-survival-prediction/data", "clean", "cv_folds.csv"))

# apply the folds to the model data.
model_data <- patient_data |>
    left_join(folds, by = "patient_id") |>
    filter(complete_case)

# load the feature sets
source(here("leukemia-survival-prediction/scripts", "feature_sets.R"))

# individual files for forest
source(here("leukemia-survival-prediction/forest", "01_baseline.R"))
# source(here("leukemia-survival-prediction/forest", "02_early_response.R"))
# source(here("leukemia-survival-prediction/forest", "03_combined.R"))
# source(here("leukemia-survival-prediction/forest", "04_evaluation.R"))
