library(ranger)
library(dplyr)
library(here)

## PURPOSE 1: Determine whether characteristics at diagnosis can predict survival.

# baseline characteristics
# Features:
    # Diagnosis Age
    # Sex
    # Race Category
    # Ethnicity Category
    # White Blood Cell Count (WBC)
    # Cell of Tumor Origin (B-cell vs. T-cell)
    # CNS Status (central nervous system involvement)
    # BCR-ABL1 Status (genetic marker)

source(here("leukemia-survival-prediction/scripts", "feature_sets.R"))

# Selecting training and validation samples
# There are five folds so we must have 5 different training and testing sets.

models <- list()
predictions <- list()

baseline_formula <- reformulate(
    baseline_vars,
    response = "deceased"
)

for (i in 1:5) {
    # extracts baseline_vars variable

    train_data = model_data |>
        filter(fold != i)

    val_data = model_data |>
        filter(fold == i)

    set.seed(5000 + i)

    rf_model <- ranger(
        baseline_formula,
        data = train_data,
        num.trees = 500,
        mtry = 2,
        min.node.size = 5,
        importance = "permutation",
        probability = TRUE,
    )

    models[[i]] <- rf_model

    predictions[[i]] <- predict(
        rf_model,
        data = val_data
    )$predictions

}



# now you have to compare the outputs against the survival outcomes in the dataset of those patients
# to see how well your random forest models performed.



