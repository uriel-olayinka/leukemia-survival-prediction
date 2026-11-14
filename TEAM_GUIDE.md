# Team guide: using the clean data

## 1. It's best to use R in RStudio (not Python or VSCode)

- Our class, our proposal, and everything I built use R. The data files (.rds) only open in R, and the tool that checks your results is an R function. If one person uses Python, their results can't go through the same check.
- RStudio needs no extra setup and makes file paths work on everyone's computer.
- Open the project by double-clicking `Leukemia Survival Prediction.Rproj`. Do not use `setwd()`.

## 2. Getting started

1.  In the RStudio Terminal tab, run `git pull`.
2.  Make your own branch: `git checkout -b your-branch-name` (for example `logistic-baseline`).
3.  Once: `install.packages(c("tidyverse", "here"))`, plus any package your model needs.
4.  Keep your scripts in your own folder (`logistic/`, `forest/`, `survival/`, or `eda/`).

## 3. Load the data (top of your script)

``` r
library(tidyverse)
library(here)
source(here("scripts", "feature_sets.R"))
source(here("scripts", "save_predictions.R"))

clean <- readRDS(here("data", "clean", "patients_clean.rds"))
folds <- read_csv(here("data", "clean", "cv_folds.csv"), show_col_types = FALSE)
model_data <- clean |> left_join(folds, by = "patient_id")
```

Use the .rds file, not the .csv. The .rds remembers the category order the models need.

## 4. Which columns your model may look at

Three lists are ready. Use them instead of typing column names: - `baseline_vars`: the child's background (age, sex, race, ethnicity, WBC, cell type, CNS status, BCR-ABL1) - `response_vars`: how the leukemia responded in the first month (blasts on days 8 and 29, MRD on day 29) - `combined_vars`: both lists together

Never use these as inputs: `outcome`, `deceased`, `os_days`, `time_to_event_days`, `patient_id`, `cohorts`, `complete_case`, `fold`. They either give away the answer or are just labels. They are all in `forbidden_vars`.

## 5. Two versions of the data

- **Version A (complete cases):** only the 1,492 children with no blanks in the 11 columns. Use `filter(complete_case)`. Baseline, response, and combined all use the same children, so comparing them is fair.
- **Version B (blanks filled in):** all 1,541 children, in `patients_imputed.rds`. Blanks were filled with best guesses, done carefully so that test children never influence the guesses.

Run each model on both versions.

## 6. How to test fairly (do not make your own groups)

Every child is already assigned to one of 5 groups (column `fold`), and everyone uses the same groups. It works like a practice exam: for each group, your model learns from the other four groups, then is tested on the group it has not seen. After 5 rounds, every child has one prediction from a model that never saw them.

Example (logistic regression, baseline features, Version A):

``` r
data_cc <- model_data |> filter(complete_case)
formula_baseline <- reformulate(baseline_vars, response = "outcome")

all_preds <- list()
for (k in 1:5) {
  train <- filter(data_cc, fold != k)
  test <- filter(data_cc, fold == k)
  model <- glm(formula_baseline, data = train, family = binomial)
  test$score <- predict(model, newdata = test, type = "response")
  all_preds[[k]] <- select(test, patient_id, fold, score)
}
preds <- bind_rows(all_preds)
```

For Version B, load the filled-in data and get each round's data like this:

``` r
imputed <- readRDS(here("data", "clean", "patients_imputed.rds"))
this_round <- filter(imputed, heldout_fold == k, imputation == 1)
train <- filter(this_round, fold != k)
test <- filter(this_round, fold == k)
```

For round `k`, only use the rows where `heldout_fold == k`. Each round has its own filled-in blanks, and mixing rounds breaks the "never saw the test group" rule. There are 5 sets of guesses per round, and using just `imputation == 1` is fine.

## 7. Save your results

``` r
save_predictions(preds, model = "logistic", feature_set = "baseline", data_version = "complete_case")
```

- `preds` has 3 columns: `patient_id`, `fold`, `score`.
- `score` is the model's predicted chance that the child died (0 to 1). Make sure it is the chance of **Deceased**, not Living.
- `feature_set` is `baseline`, `response`, or `combined`. `data_version` is `complete_case` or `imputed`.
- The function stops with a message if something is wrong (wrong children, duplicates, wrong fold numbers, scores outside 0 to 1).
- That makes 6 files per model (3 feature sets x 2 data versions). Commit the files in `results/predictions/` on your branch.

## 8. Survival models

- Use `os_days` (time) with `deceased` (1 = died).
- Do not use `time_to_event_days`. It is the time to the first relapse, not the time to death.
- 6 children have no `os_days`. Drop them.
- Save with `score_type = "risk_score"` (higher means more likely to die sooner).

## 9. Questions

Column meanings are in `data/clean/data_dictionary.csv`. If something is confusing or you hit an error, feel free to ask Uriel before building your own workaround.
