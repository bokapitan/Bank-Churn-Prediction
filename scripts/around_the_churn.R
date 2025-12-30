# ==============================================================================
# File: around_the_churn.R
# Purpose: Machine Learning Logic
#          Handles partitioning, SMOTE balancing, Model Training, and Prediction.
# ==============================================================================

#' @title Perform Churn Analysis and Modeling
#' @description Partitions data, cleans IDs to prevent leakage, balances data with SMOTE,
#'              trains models, and returns predictions attached to original IDs.
perform_churn_modeling <- function(data_frame, target_var_name = "Exited", max_sample_size = NULL) {
  
  # Ensure target is a Factor (Critical for Classification)
  data_frame[[target_var_name]] <- base::as.factor(data_frame[[target_var_name]])
  
  # Load dependencies quietly
  required_packages <- c("randomForest", "themis", "recipes", "caret", "dplyr", "stats")
  for (pkg in required_packages) {
    if (!requireNamespace(pkg, quietly = TRUE)) install.packages(pkg)
  }
  
  base::cat("--- Starting Churn Modeling ---\n")
  
  # --- STEP 1: PARTITIONING (Keep IDs!) ---------------------------------------
  # We split the data BEFORE removing IDs. This ensures we can trace predictions
  # back to specific customers later.
  train_index <- caret::createDataPartition(data_frame[[target_var_name]], p = 0.70, list = FALSE)
  train_data  <- data_frame[train_index, ]
  test_data   <- data_frame[-train_index, ]
  
  base::cat(sprintf("Training size: %d rows | Testing size: %d rows\n", nrow(train_data), nrow(test_data)))
  
  
  # --- STEP 2: LEAKAGE PREVENTION ("Bait & Switch") ---------------------------
  # We create "Safe" versions of the data by stripping out IDs and variables
  # that would allow the model to cheat (like 'Complain').
  columns_to_hide <- c("RowNumber", "CustomerId", "Surname", "Complain")
  
  train_data_safe <- train_data[, !(names(train_data) %in% columns_to_hide)]
  test_data_safe  <- test_data[, !(names(test_data) %in% columns_to_hide)]
  
  
  # --- STEP 3: SMOTE BALANCING ------------------------------------------------
  # Synthetic Minority Over-sampling Technique to handle class imbalance.
  base::cat("Applying SMOTE to balance classes...\n")
  
  churn_recipe <- recipes::recipe(Exited ~ ., data = train_data_safe) |>
    recipes::step_dummy(recipes::all_nominal_predictors()) |>
    themis::step_smote(Exited, over_ratio = 1)
  
  prepared_recipe <- recipes::prep(churn_recipe)
  train_data_balanced <- recipes::bake(prepared_recipe, new_data = train_data_safe)
  
  # Shuffle the balanced data
  train_data_balanced <- train_data_balanced[sample(nrow(train_data_balanced)), ]
  
  
  # --- STEP 4: MODEL TRAINING -------------------------------------------------
  
  # Prepare Formula
  all_predictors <- setdiff(names(train_data_balanced), target_var_name)
  formula_full   <- stats::as.formula(paste(target_var_name, "~", paste(all_predictors, collapse = " + ")))
  
  # Model A: Logistic Regression (with Stepwise Selection)
  base::cat("Training Logistic Regression...\n")
  lr_null <- stats::glm(Exited ~ 1, data = train_data_balanced, family = stats::binomial(link = "logit"))
  lr_selected_model <- stats::step(lr_null, scope = list(lower = ~1, upper = formula_full), direction = "both", trace = 0)
  
  # Model B: Random Forest
  base::cat("Training Random Forest...\n")
  rf_model <- randomForest::randomForest(formula = formula_full, data = train_data_balanced, ntree = 300, importance = TRUE)
  
  
  # --- STEP 5: PREDICTION -----------------------------------------------------
  # We predict using 'test_data_safe' (No IDs) so the model doesn't crash.
  test_data_processed <- recipes::bake(prepared_recipe, new_data = test_data_safe) |> dplyr::select(-Exited)
  
  # LR Predictions (Threshold > 0.35)
  lr_probs <- stats::predict(lr_selected_model, newdata = test_data_processed, type = "response")
  lr_preds <- factor(ifelse(lr_probs > 0.35, 1, 0), levels = c(0, 1))
  
  # RF Predictions
  rf_preds <- stats::predict(rf_model, newdata = test_data_processed, type = "class")
  
  
  # --- STEP 6: RETURN RESULTS -------------------------------------------------
  # Crucially, we return 'train_data' and 'test_data' (the versions WITH IDs)
  # so the app can display names alongside the predictions.
  base::cat("Modeling Complete.\n")
  
  return(list(
    lr_model = lr_selected_model,
    rf_model = rf_model,
    train_data = train_data, 
    test_data = test_data,
    lr_predictions = lr_preds,
    rf_predictions = rf_preds
  ))
}