# ==============================================================================
# File: americas_next_top_model.R
# Purpose: Output Generation & Evaluation
#          Calculates metrics, builds the ensemble, and formats data for Shiny.
# ==============================================================================

#' @title Output and Evaluate Models
#' @description Returns a clean list of tables and plots for the Shiny App.
output_model_results <- function(results_list) {
  
  if (base::is.null(results_list)) return(NULL)
  
  # --- 1. ENSEMBLE LOGIC (The "Union" Approach) -------------------------------
  # We use an OR rule: If EITHER model predicts Churn (1), we flag as Churn.
  # This prioritizes Sensitivity (catching churners) over Precision.
  
  lr_num <- base::as.numeric(base::as.character(results_list$lr_predictions))
  rf_num <- base::as.numeric(base::as.character(results_list$rf_predictions))
  
  ensemble_predictions_num <- base::ifelse(lr_num == 1 | rf_num == 1, 1, 0)
  ensemble_predictions_factor <- base::factor(ensemble_predictions_num, levels = base::c(0, 1))
  
  
  # --- 2. CALCULATE METRICS ---------------------------------------------------
  # Generate confusion matrices for all three approaches.
  lr_conf_matrix       <- caret::confusionMatrix(results_list$lr_predictions, results_list$test_data$Exited, positive = "1")
  rf_conf_matrix       <- caret::confusionMatrix(results_list$rf_predictions, results_list$test_data$Exited, positive = "1")
  ensemble_conf_matrix <- caret::confusionMatrix(ensemble_predictions_factor, results_list$test_data$Exited, positive = "1")
  
  # Helper function to extract tidy metrics
  get_metrics <- function(cm, model_name) {
    base::data.frame(
      Model = model_name,
      Accuracy = base::round(cm$overall["Accuracy"], 4),
      Sensitivity = base::round(cm$byClass["Sensitivity"], 4),
      Specificity = base::round(cm$byClass["Specificity"], 4),
      Balanced_Accuracy = base::round(cm$byClass["Balanced Accuracy"], 4),
      stringsAsFactors = FALSE
    )
  }
  
  summary_table <- base::rbind(
    get_metrics(lr_conf_matrix, "Logistic Regression"),
    get_metrics(rf_conf_matrix, "Random Forest"),
    get_metrics(ensemble_conf_matrix, "Ensemble (Union)")
  )
  
  
  # --- 3. EXTRACT FEATURE IMPORTANCE ------------------------------------------
  
  # A. Random Forest (Mean Decrease Gini)
  # -------------------------------------
  imp_matrix <- randomForest::importance(results_list$rf_model)
  rf_importance_df <- data.frame(Feature = rownames(imp_matrix), Importance = imp_matrix[, "MeanDecreaseGini"])
  rf_importance_df <- rf_importance_df[order(rf_importance_df$Importance, decreasing = TRUE), ]
  
  # Highlight Top 5 drivers
  rf_importance_df$Highlight <- ifelse(seq_len(nrow(rf_importance_df)) <= 5, "Top Driver", "Normal")
  
  # B. Logistic Regression (Statistical Significance)
  # -------------------------------------------------
  lr_summ <- summary(results_list$lr_model)$coefficients
  lr_summ <- lr_summ[rownames(lr_summ) != "(Intercept)", , drop = FALSE] # Remove Intercept
  
  lr_importance_df <- data.frame(
    Feature = rownames(lr_summ),
    Importance = abs(lr_summ[, "z value"]), 
    P_Value = lr_summ[, "Pr(>|z|)"]
  )
  
  # Highlight Significant variables (p < 0.05)
  lr_importance_df$Highlight <- ifelse(lr_importance_df$P_Value < 0.05, "Significant", "Not Significant")
  
  
  # --- 4. PREPARE FINAL DATASETS ----------------------------------------------
  
  # Attach predictions to the Test Data
  final_test_data <- results_list$test_data
  final_test_data$LR_Prediction <- results_list$lr_predictions
  final_test_data$RF_Prediction <- results_list$rf_predictions
  final_test_data$Ensemble_Prediction <- ensemble_predictions_factor
  
  # Filter for Likely Churners (Target List)
  likely_churners <- base::subset(final_test_data, Ensemble_Prediction == 1)
  
  # Get Training Data (History)
  final_train_data <- results_list$train_data
  
  
  # --- 5. RETURN LIST ---------------------------------------------------------
  return(base::list(
    summary_table = summary_table,
    likely_churners = likely_churners,
    all_test_data = final_test_data,
    all_train_data = final_train_data,
    rf_importance = rf_importance_df,
    lr_importance = lr_importance_df
  ))
}