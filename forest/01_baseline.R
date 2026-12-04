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

# outcome variable: deceased: 0  or 1

source(here("scripts", "feature_sets.R"))

# Selecting training and validation samples
# There are five folds so we must have 5 different training and testing sets.

models <- list()
predictions <- list()
predicted_status <- list()
ground_truth_status <- list()

baseline_formula <- reformulate(
    baseline_vars,
    response = "deceased"
)

# # Outcomes are categorical, giving them meaningful names
# model_data$deceased <- factor(
#   model_data$deceased,
#   levels = c(0, 1),
#   labels = c("Living", "Deceased")
# )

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
        num.trees = 700,
        mtry = 7,
        min.node.size = 5,
        importance = "permutation",
        probability = TRUE,
        class.weights = c(
          Living = 1,
          Deceased = 5.24 
        )
    )

    models[[i]] <- rf_model

    predictions[[i]] <- predict(
        rf_model,
        data = val_data
    )$predictions
    
    # models[[i]]$forest$levels
    # head(predictions[[i]])
    
    death_probabilities <- predictions[[i]][, "Deceased"]
    
    # process predictions
    predicted_status[[i]] <- ifelse(
      death_probabilities < 0.3,
      "Living",
      "Deceased"
    )
    
    # get the actual data
    ground_truth_status[[i]] <- val_data$deceased
}

print(table(train_data$deceased, useNA = "ifany"))

head(predicted_status)

# combine data from all 5 folds into two vectors
all_predicted <- unlist(predicted_status)
all_actual <- unlist(ground_truth_status)

conf_matrix <- table(
  Actual = all_actual,
  Predicted = all_predicted
)

print(conf_matrix)

# Deceased status is the positive class

# matrix[row, column] row = actual, col = prediction
TP <- conf_matrix["Deceased", "Deceased"]
TN <- conf_matrix["Living", "Living"]
FP <- conf_matrix["Living", "Deceased"]
FN <- conf_matrix["Deceased", "Living"]

# Specificity -> How well the model identifies actual negative cases
# Sensitivity/Recall -> How well the model identifies actual positive classes

accuracy <- (TP + TN) / (TP + TN + FP + FN)
precision <- TP / (TP + FP)
recall <- TP / (TP + FN)
specificity <- TN / (TN + FP)

accuracy
precision
recall
specificity


# With a Threshold of 0.5
# Analysis: It appears that class imbalance has caused the random forest model to perform
#         poorly on recognizing patients that are deceased. Further investigation is needed.

# Accuracy: 0.8337802
# Precision: 0.3333333
# Recall: 0.0376569
# Specificity: 0.9856345


# With a threshold of 0.3
# Analysis: Substantial improvement from 0.5, but at the cost of incorrectly identifying more living patients as deceased. At both
# Thresholds, our rf model has difficulty identifying deceased class for either thresholds 0.3 and 0.5.
# > accuracy
# [1] 0.8069705
# > precision
# [1] 0.3459119
# > recall
# [1] 0.2301255
# > specificity
# [1] 0.9169992

library(pROC)

# return every row in deceased column
all_death_probabilities <- unlist(
  lapply(predictions, function(x) x[,"Deceased"])
)

# across 5 folds, return actual deceased status
all_actual <- as.character(unlist(ground_truth_status))


baseline_results <- list(
  actual = all_actual,
  probabilities = all_death_probabilities
)

# 
# thresholds <- seq(0.1, 0.9, by = 0.1)
# thresholds_res <- lapply(thresholds, function(threshold) {
# 
#   predicted_status <- ifelse(
#     all_death_probabilities < threshold,
#     "Living",
#     "Deceased"
#   )
# 
#   tp <- sum(predicted_status == "Deceased" & all_actual == "Deceased")
#   fp <- sum(predicted_status == "Deceased" & all_actual == "Living")
#   fn <- sum(predicted_status == "Living" & all_actual == "Deceased")
#   tn <- sum(predicted_status == "Living" & all_actual == "Living")
# 
#   data.frame(
#     threshold = threshold,
#     precision = tp / (tp + fp),
#     recall = tp / (fn + tp),
#     specificity = tn / (tn + fp)
#   )
# })
# 
# 
# thresholds_table <- dplyr::bind_rows(thresholds_res)
# View(thresholds_table)
# 
# # roc calculation
# roc_result <- roc(
#   response = all_actual,
#   predictor = all_death_probabilities,
#   levels = c("Living", "Deceased"),
#   direction = "<"
# )
# 
# auc(roc_result)
# ## ROC-AUC score is 0.6976
# ## ROC-AUC is independent from threshold 0.3 because it depends on probabilities
# 
# windows(width=8, height=6)
# 
# # plotting ROC-AUC
# plot(
#   roc_result,
#   main = "Baseline Random Forest ROC Curve",
#   col = "blue",
#   lwd = 2
# )




