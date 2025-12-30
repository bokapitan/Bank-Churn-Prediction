# ==============================================================================
# File: all_about_that_bank_2.R
# Purpose: Data Preparation & Validation
#          Defines required columns and creates the cleaning function.
# ==============================================================================

# --- 1. Define Data Requirements ----------------------------------------------

# Columns that MUST be treated as Text/Categories (Factors)
MUST_BE_FACTORS <- c("Surname", "Geography", "Gender")

# Columns that MUST be treated as Numbers
MUST_BE_NUMERIC <- c("CreditScore", "Age", "Tenure", "balance", 
                     "NumOfProduct", "HasCrCard", "IsActiveMember", 
                     "EstimatedSalary", "Exited")

# Combined list for validation checks
MANDATORY_COLUMNS <- c(MUST_BE_FACTORS, MUST_BE_NUMERIC)

# Optional column configuration
OPTIONAL_COLUMNS <- list(
  Complain = "numeric"  # If present, use it. If missing, fill with 0.
)


#' @title Data Preparation Function
#' @description Validates column presence, fixes case sensitivity, coerces types,
#'              and handles missing values.
prepare_bank_data <- function() {
  
  # --- 2. Instructions (Console Output) ---
  base::cat("\n=== CHURN PREDICTION DATA PREPARATION TOOL ===\n")
  base::cat("Your dataset MUST contain the following columns:\n")
  
  base::cat("\nRequired Factors:\n")
  for (col in MUST_BE_FACTORS) base::cat(sprintf("- %s\n", col))
  
  base::cat("\nRequired Numerics:\n")
  for (col in MUST_BE_NUMERIC) base::cat(sprintf("- %s\n", col))
  
  # --- 3. File Selection (Console/RStudio API) ---
  base::cat("\nOpening file selection dialog...\n")
  
  file_path <- base::tryCatch({
    if (!base::requireNamespace("rstudioapi", quietly = TRUE)) {
      utils::install.packages("rstudioapi")
    }
    if (rstudioapi::isAvailable()) {
      rstudioapi::selectFile(caption = "Select CSV", filter = "CSV Files (*.csv)")
    } else {
      base::file.choose()
    }
  }, error = function(e) {
    base::readline(prompt="Error opening dialog. Enter full file path: ")
  })
  
  if (base::is.null(file_path) || base::nchar(file_path) == 0) {
    base::stop("Error: No file selected.")
  }
  
  # --- 4. Load Data ---
  base::cat(sprintf("Loading: %s\n", file_path))
  df <- utils::read.csv(file_path, stringsAsFactors = FALSE)
  
  
  # --- 5. Validation & Case Correction ---
  # Standardize all column names to lowercase for comparison
  df_names_lower <- base::tolower(base::names(df))
  all_required   <- base::c(MANDATORY_COLUMNS, base::names(OPTIONAL_COLUMNS))
  missing_cols   <- base::c()
  
  for (correct_name in all_required) {
    lower_name <- base::tolower(correct_name)
    
    if (lower_name %in% df_names_lower) {
      # Fix casing if it exists but looks different (e.g., "age" -> "Age")
      col_idx <- base::which(df_names_lower == lower_name)
      if (base::names(df)[col_idx] != correct_name) {
        base::names(df)[col_idx] <- correct_name
      }
    } else if (correct_name %in% MANDATORY_COLUMNS) {
      missing_cols <- base::c(missing_cols, correct_name)
    }
  }
  
  if (length(missing_cols) > 0) {
    base::stop(paste("Missing Mandatory Columns:", paste(missing_cols, collapse=", ")))
  }
  
  # Handle Optional 'Complain' column
  if (!"Complain" %in% base::names(df)) {
    df[["Complain"]] <- 0
    base::cat("Note: Added missing optional column 'Complain' (filled with 0).\n")
  }
  
  
  # --- 6. Type Coercion ---
  base::cat("\nEnsuring correct data types...\n")
  
  # Convert Factors
  for (col in MUST_BE_FACTORS) {
    if (col %in% base::names(df)) df[[col]] <- base::as.factor(df[[col]])
  }
  
  # Convert Numerics
  for (col in MUST_BE_NUMERIC) {
    if (col %in% base::names(df) && !base::is.numeric(df[[col]])) {
      df[[col]] <- base::suppressWarnings(base::as.numeric(df[[col]]))
    }
  }
  
  # Remove extra text columns (Cleanup)
  final_req_names <- base::c(all_required)
  cols_to_keep    <- base::c(final_req_names, base::setdiff(base::names(df), final_req_names))
  cols_to_remove  <- base::c()
  
  for (col in cols_to_keep) {
    if (!col %in% final_req_names && base::is.character(df[[col]])) {
      cols_to_remove <- base::c(cols_to_remove, col)
    }
  }
  
  if (length(cols_to_remove) > 0) {
    df <- df[, !(base::names(df) %in% cols_to_remove)]
  }
  
  
  # --- 7. Final Cleanup ---
  df_cleaned <- stats::na.omit(df)
  base::cat("Data Preparation Complete.\n")
  
  return(df_cleaned)
}