
# Helper function to calculate model metrics.
evaluate_model <- function(actual, probabilities, threshold = 0.3) {
  
  # STEP 1: Convert probabilities into predicted classes
  predicted_status = ifelse(
    probabilities < threshold,
    "Living",
    "Deceased"
  )
  
  # STEP 2: Create the confusion matrix
  conf_matrix <- table(
    Actual = factor(actual, levels = c("Living", "Deceased")),
    Predicted = factor(predicted_status, levels = c("Living", "Deceased"))
  )
  
  # STEP 3: Extract TP, TN, FP, FN
  TP <- conf_matrix["Deceased", "Deceased"]
  TN <- conf_matrix["Living", "Living"]
  FP <- conf_matrix["Living", "Deceased"]
  FN <- conf_matrix["Deceased", "Living"]
  
  # STEP 4: Calculate classification metrics
  precision <- TP / (TP + FP)
  recall <- TP / (TP + FN)
  specificity <- TN / (TN + FP)
  accuracy <- (TP + TN) / (TP + FN + FP + TN)
  
  # STEP 5: Calculate ROC-AUC
  roc_result = roc(
    response = actual,
    predictor = probabilities,
    levels = c("Living", "Deceased"),
    direction = "<"
  )
  
  # STEP 6: Return all metrics in one row. [col names]
  return(data.frame(
    Accuracy = accuracy, 
    Precision = precision, 
    Recall = recall, 
    Specificity = specificity, 
    ROC_AUC = as.numeric(auc(roc_result))
  ))
}




