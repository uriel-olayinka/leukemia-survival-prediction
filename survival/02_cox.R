library(tidyverse)
library(here)
library(survival)
source(here("scripts", "feature_sets.R"))
source(here("scripts", "save_predictions.R"))

clean <- readRDS(here("data", "clean", "patients_clean.rds"))
folds <- read_csv(here("data", "clean", "cv_folds.csv"), show_col_types = FALSE)
model_data <- clean |> left_join(folds, by = "patient_id")

# Version A: complete cases, with survival time
data_cc <- model_data |> filter(complete_case, !is.na(os_days))
nrow(data_cc)   # expect 1486

run_cox <- function(vars, feature_set_name) {
  f <- as.formula(
    paste("Surv(os_days, deceased) ~", paste(vars, collapse = " + "))
  )
  all_preds <- list()
  fold_c <- numeric(5)
  
  for (k in 1:5) {
    train <- filter(data_cc, fold != k)
    test  <- filter(data_cc, fold == k)
    
    model <- coxph(f, data = train)
    test$score <- predict(model, newdata = test, type = "risk")
    
    all_preds[[k]] <- select(test, patient_id, fold, score)
    fold_c[k] <- concordance(Surv(os_days, deceased) ~ score,
                             data = test, reverse = TRUE)$concordance
  }
  
  preds <- bind_rows(all_preds)
  save_predictions(preds, model = "cox", feature_set = feature_set_name,
                   data_version = "complete_case", score_type = "risk_score")
  
  tibble(feature_set = feature_set_name,
         c_index = round(mean(fold_c), 3))
}

results <- bind_rows(
  run_cox(baseline_vars, "baseline"),
  run_cox(response_vars, "response"),
  run_cox(combined_vars, "combined")
)
results

