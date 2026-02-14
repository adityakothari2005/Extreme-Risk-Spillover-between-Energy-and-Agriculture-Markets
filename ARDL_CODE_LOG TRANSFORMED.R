# ============================================================================
# ARDL MODEL ANALYSIS WITH LOG TRANSFORMATION
# Dependent Variable: log(M3)
# Excluded Variables: Exchange Rate, Repo Rate, VIX
# Auto Lag Selection using Information Criteria
# ============================================================================

# Install required packages (run once)
# install.packages(c("readxl", "ARDL", "dynamac", "tseries", "lmtest", "urca", "writexl"))

# Load required libraries
library(readxl)
library(ARDL)
library(dynamac)
library(tseries)
library(lmtest)
library(urca)
library(writexl)

# ============================================================================
# 1. LOAD AND PREPARE DATA
# ============================================================================

cat("\n============================================================================\n")
cat("STEP 1: LOADING DATA\n")
cat("============================================================================\n")

# Set your file path
file_path <- "C:/Users/shwet/Downloads/data file (1).xlsx"

# Read the data
data <- read_excel(file_path, sheet = "Combined data")

# Display basic info
cat("\nData loaded successfully!\n")
cat("Dimensions:", dim(data), "\n")
cat("Date Range:", as.character(min(data$Time)), "to", as.character(max(data$Time)), "\n")
cat("\nOriginal Variables:\n")
print(names(data))

# Prepare the data
# Clean column names (replace spaces and special characters with underscores)
names(data) <- gsub(" ", "_", names(data))
names(data) <- gsub("/", "_", names(data))
names(data) <- gsub("-", "_", names(data))

# Store time column for later use
time_col <- data$Time

# Remove Time column for modeling (keep for reference)
data_ts <- data[, -1]  # Remove first column (Time)

# ============================================================================
# 2. EXCLUDE SPECIFIED VARIABLES
# ============================================================================

cat("\n============================================================================\n")
cat("STEP 2: EXCLUDING VARIABLES\n")
cat("============================================================================\n")

# Variables to exclude (adjust these names based on your actual column names)
exclude_vars <- c("Exchange_rate", "VIX", 
                  "exchange_rate", "repo_rate", "vix",
                  "Repo", "Exchange", "EXCHANGE_RATE", "REPO_RATE")

# Find which excluded variables actually exist in the data
existing_exclude <- intersect(names(data_ts), exclude_vars)

cat("\nVariables to exclude:", paste(exclude_vars, collapse = ", "), "\n")
cat("Variables actually found and excluded:", paste(existing_exclude, collapse = ", "), "\n")

# Remove excluded variables
if(length(existing_exclude) > 0) {
  data_ts <- data_ts[, !(names(data_ts) %in% existing_exclude)]
  cat("\n✓ Successfully excluded", length(existing_exclude), "variable(s)\n")
} else {
  cat("\n⚠ Warning: None of the specified exclusion variables found in dataset\n")
  cat("Available variables:", paste(names(data_ts), collapse = ", "), "\n")
  cat("Please verify variable names in your Excel file\n")
}

cat("\nRemaining variables:\n")
print(names(data_ts))

# ============================================================================
# 3. LOG TRANSFORMATION
# ============================================================================

cat("\n============================================================================\n")
cat("STEP 3: LOG TRANSFORMATION\n")
cat("============================================================================\n")

# Store original data for reference
data_original <- data_ts

# Apply natural log transformation to all variables
# Note: Ensure all values are positive before log transformation
cat("\nChecking for non-positive values before log transformation...\n")

for(col in names(data_ts)) {
  min_val <- min(data_ts[[col]], na.rm = TRUE)
  if(min_val <= 0) {
    cat("⚠ Warning:", col, "has non-positive values (min =", min_val, ")\n")
    cat("  Adding constant to make all values positive...\n")
    data_ts[[col]] <- data_ts[[col]] + abs(min_val) + 1
  }
}

# Apply log transformation
data_ts_log <- as.data.frame(lapply(data_ts, log))
names(data_ts_log) <- paste0("log_", names(data_ts))

cat("\n✓ Log transformation completed\n")
cat("New variable names:\n")
print(names(data_ts_log))

# Update data_ts to use log-transformed data
data_ts <- data_ts_log

cat("\nNumber of observations:", nrow(data_ts), "\n")

# ============================================================================
# 4. STATIONARITY TESTING (ADF Test)
# ============================================================================

cat("\n============================================================================\n")
cat("STEP 4: STATIONARITY TESTS (Augmented Dickey-Fuller)\n")
cat("On Log-Transformed Data\n")
cat("============================================================================\n")

stationarity_results <- data.frame(
  Variable = character(),
  ADF_Statistic = numeric(),
  P_Value = numeric(),
  Stationary = character(),
  stringsAsFactors = FALSE
)

for (col in names(data_ts)) {
  adf_test <- adf.test(data_ts[[col]], alternative = "stationary")
  
  is_stationary <- ifelse(adf_test$p.value < 0.05, "Yes (I(0))", "No (I(1))")
  
  stationarity_results <- rbind(stationarity_results, 
                                data.frame(
                                  Variable = col,
                                  ADF_Statistic = round(adf_test$statistic, 4),
                                  P_Value = round(adf_test$p.value, 4),
                                  Stationary = is_stationary,
                                  stringsAsFactors = FALSE
                                ))
  
  cat("\n", col, ":\n", sep = "")
  cat("  ADF Statistic:", round(adf_test$statistic, 4), "\n")
  cat("  P-value:", round(adf_test$p.value, 4), "\n")
  cat("  Stationary at 5% level:", is_stationary, "\n")
}

print(stationarity_results)

# ============================================================================
# 5. AUTO LAG SELECTION
# ============================================================================

cat("\n============================================================================\n")
cat("STEP 5: AUTOMATIC LAG ORDER SELECTION\n")
cat("============================================================================\n")

# Prepare variables (using log_M3 as dependent variable)
dependent_var <- "log_M3"
independent_vars <- setdiff(names(data_ts), dependent_var)

cat("\nDependent Variable:", dependent_var, "\n")
cat("Independent Variables:", paste(independent_vars, collapse = ", "), "\n")

# Auto lag selection (testing up to 4 lags)
cat("\nSearching for optimal lag order (max lag = 4)...\n")

# Use auto_ardl for automatic model selection
ardl_models <- auto_ardl(
  formula = as.formula(paste(dependent_var, "~", paste(independent_vars, collapse = " + "))),
  data = data_ts,
  max_order = 4,  # Maximum lag order to test
  selection = "AIC"  # Can use "AIC", "BIC", or "AICc"
)

cat("\n=== BEST MODEL SELECTED ===\n")
print(ardl_models$best_model)
cat("\nOptimal lag order:", ardl_models$best_order, "\n")
cat("AIC:", AIC(ardl_models$best_model), "\n")
cat("BIC:", BIC(ardl_models$best_model), "\n")

# ============================================================================
# 6. ESTIMATE ARDL MODEL
# ============================================================================

cat("\n============================================================================\n")
cat("STEP 6: ARDL MODEL ESTIMATION RESULTS\n")
cat("============================================================================\n")

# Get the best model
best_ardl <- ardl_models$best_model

# Model summary
cat("\n=== MODEL SUMMARY ===\n")
print(summary(best_ardl))

# Coefficients table
cat("\n=== COEFFICIENT ESTIMATES ===\n")
coef_table <- summary(best_ardl)$coefficients
print(round(coef_table, 6))

# Model diagnostics
cat("\n=== MODEL FIT STATISTICS ===\n")
cat("R-squared:", round(summary(best_ardl)$r.squared, 4), "\n")
cat("Adjusted R-squared:", round(summary(best_ardl)$adj.r.squared, 4), "\n")
cat("AIC:", round(AIC(best_ardl), 2), "\n")
cat("BIC:", round(BIC(best_ardl), 2), "\n")
cat("Log-Likelihood:", round(logLik(best_ardl)[1], 2), "\n")

# ============================================================================
# 7. BOUNDS TEST FOR COINTEGRATION
# ============================================================================

cat("\n============================================================================\n")
cat("STEP 7: BOUNDS TEST FOR COINTEGRATION\n")
cat("============================================================================\n")

# Perform bounds test on the fitted ARDL model (not on auto_ardl results)
tryCatch({
  bounds <- bounds_f_test(ardl_model, case = 3)  # Case 3: unrestricted constant, no trend
  
  cat("\n=== BOUNDS TEST RESULTS ===\n")
  print(bounds)
  
  # Extract F-statistic
  f_stat <- bounds$statistic
  k <- bounds$k  # Number of regressors
  
  cat("\nF-statistic:", round(f_stat, 4), "\n")
  cat("Number of independent variables (k):", k, "\n")
  
  # Pesaran et al. (2001) critical values for case 3
  # Note: These are for k=5, adjust if your k is different
  critical_values <- data.frame(
    Significance_Level = c("10%", "5%", "2.5%", "1%"),
    I0_Lower_Bound = c(2.08, 2.39, 2.70, 3.06),
    I1_Upper_Bound = c(3.00, 3.38, 3.73, 4.15)
  )
  
  cat("\nPesaran et al. (2001) Critical Values (Case 3):\n")
  print(critical_values)
  
  cat("\nInterpretation:\n")
  if(f_stat > critical_values$I1_Upper_Bound[2]) {  # Compare with 5% upper bound
    cat("✓ F-statistic (", round(f_stat, 4), ") > Upper bound (I(1)) at 5%\n")
    cat("  → REJECT null hypothesis: COINTEGRATION EXISTS\n")
    cointegration_result <- "Cointegration exists"
  } else if(f_stat < critical_values$I0_Lower_Bound[2]) {  # Compare with 5% lower bound
    cat("✗ F-statistic (", round(f_stat, 4), ") < Lower bound (I(0)) at 5%\n")
    cat("  → CANNOT REJECT null hypothesis: NO COINTEGRATION\n")
    cointegration_result <- "No cointegration"
  } else {
    cat("⚠ F-statistic (", round(f_stat, 4), ") is BETWEEN bounds at 5%\n")
    cat("  → Result is INCONCLUSIVE\n")
    cat("  → Consider using more advanced tests or checking for structural breaks\n")
    cointegration_result <- "Inconclusive"
  }
  
  # Create bounds test summary
  bounds_summary <- data.frame(
    Metric = c("F-Statistic", 
               "K (Independent Variables)",
               "Critical Value 5% - I(0)",
               "Critical Value 5% - I(1)",
               "Conclusion"),
    Value = c(round(f_stat, 4),
              k,
              critical_values$I0_Lower_Bound[2],
              critical_values$I1_Upper_Bound[2],
              cointegration_result)
  )
  
  cat("\n=== SUMMARY ===\n")
  print(bounds_summary)
  
}, error = function(e) {
  cat("\n❌ Error in bounds test:", conditionMessage(e), "\n")
  cat("This might be due to:\n")
  cat("1. Model specification issues\n")
  cat("2. Insufficient observations\n")
  cat("3. Variables not properly defined\n")
  
  bounds_summary <- data.frame(
    Test = "Bounds F-Test",
    Result = paste("Error:", conditionMessage(e))
  )
})
# ============================================================================
# 8. LONG-RUN COEFFICIENTS
# ============================================================================

cat("\n============================================================================\n")
cat("STEP 8: LONG-RUN EQUILIBRIUM COEFFICIENTS\n")
cat("============================================================================\n")

# Calculate long-run multipliers
coefs <- coef(best_ardl)
coef_names <- names(coefs)

cat("\n=== LONG-RUN COEFFICIENTS ===\n")
cat("Note: These are elasticities due to log transformation.\n")
cat("Interpretation: A 1% change in X leads to LR_coef% change in M3.\n\n")

# Get sum of lagged dependent variable coefficients
dep_var_pattern <- paste0("^L\\(", dependent_var)
m3_lags <- coefs[grepl(dep_var_pattern, coef_names)]
sum_m3_lags <- sum(m3_lags)

# Store long-run results
lr_results <- data.frame(
  Variable = character(),
  LongRun_Coefficient = numeric(),
  Interpretation = character(),
  stringsAsFactors = FALSE
)

# For each independent variable
for (var in independent_vars) {
  # Get all coefficients for this variable (contemporaneous and lags)
  var_pattern <- paste0("(^", var, "$|^L\\(", var, ")")
  var_coefs <- coefs[grepl(var_pattern, coef_names)]
  
  if (length(var_coefs) > 0) {
    # Long-run multiplier
    lr_coef <- sum(var_coefs) / (1 - sum_m3_lags)
    
    # Interpretation
    interp <- sprintf("1%% change → %.3f%% change in M3", lr_coef)
    
    lr_results <- rbind(lr_results,
                        data.frame(
                          Variable = var,
                          LongRun_Coefficient = round(lr_coef, 6),
                          Interpretation = interp,
                          stringsAsFactors = FALSE
                        ))
    
    cat(sprintf("%-30s: %10.6f  (%s)\n", var, lr_coef, interp))
  }
}

# ============================================================================
# 9. ERROR CORRECTION MODEL (ECM)
# ============================================================================

cat("\n============================================================================\n")
cat("STEP 9: ERROR CORRECTION MODEL (ECM)\n")
cat("============================================================================\n")

# Convert to ECM representation
ecm_model <- recm(best_ardl, case = 3)

cat("\n=== ECM REPRESENTATION ===\n")
print(summary(ecm_model))

cat("\n=== ERROR CORRECTION TERM ===\n")
cat("The coefficient of the error correction term (ect) shows the speed of adjustment.\n")
cat("It should be negative and significant for valid cointegration.\n")

# ============================================================================
# 10. DIAGNOSTIC TESTS
# ============================================================================

cat("\n============================================================================\n")
cat("STEP 10: DIAGNOSTIC TESTS\n")
cat("============================================================================\n")

# Breusch-Godfrey test for serial correlation
cat("\n=== SERIAL CORRELATION TEST (Breusch-Godfrey) ===\n")
bg_test <- bgtest(best_ardl, order = 4)
print(bg_test)
cat("Interpretation: p-value >0.05 suggests no serial correlation\n")

# Breusch-Pagan test for heteroskedasticity
cat("\n=== HETEROSKEDASTICITY TEST (Breusch-Pagan) ===\n")
bp_test <- bptest(best_ardl)
print(bp_test)
cat("Interpretation: p-value >0.05 suggests homoskedasticity\n")

# RESET test for functional form
cat("\n=== FUNCTIONAL FORM TEST (RESET) ===\n")
reset_test <- resettest(best_ardl, power = 2:3, type = "fitted")
print(reset_test)
cat("Interpretation: p-value >0.05 suggests correct functional form\n")

# ============================================================================
# 11. RESIDUAL DIAGNOSTICS
# ============================================================================

cat("\n============================================================================\n")
cat("STEP 11: RESIDUAL ANALYSIS\n")
cat("============================================================================\n")

residuals <- residuals(best_ardl)

# Normality test (Jarque-Bera)
cat("\n=== NORMALITY TEST (Jarque-Bera) ===\n")
jb_test <- jarque.bera.test(residuals)
print(jb_test)
cat("Interpretation: p-value >0.05 suggests residuals are normally distributed\n")

# ============================================================================
# 12. PREPARE FITTED VALUES AND RESIDUALS
# ============================================================================

cat("\n============================================================================\n")
cat("STEP 12: FITTED VALUES AND RESIDUALS\n")
cat("============================================================================\n")

# Get fitted values and residuals
fitted_vals <- fitted(best_ardl)
residuals_vals <- residuals(best_ardl)

# Create results dataframe (align with time)
n_obs <- length(fitted_vals)
time_subset <- time_col[(length(time_col) - n_obs + 1):length(time_col)]

results_df <- data.frame(
  Time = time_subset,
  Actual_Log = data_ts[[dependent_var]][(nrow(data_ts) - n_obs + 1):nrow(data_ts)],
  Fitted_Log = fitted_vals,
  Residuals = residuals_vals,
  Actual_Original = exp(data_ts[[dependent_var]][(nrow(data_ts) - n_obs + 1):nrow(data_ts)]),
  Fitted_Original = exp(fitted_vals)
)

cat("\n✓ Fitted values and residuals prepared\n")

# ============================================================================
# 13. SAVE ALL RESULTS TO EXCEL
# ============================================================================

cat("\n============================================================================\n")
cat("STEP 13: SAVING ALL RESULTS TO EXCEL\n")
cat("============================================================================\n")

# Sheet 1: Model Summary
model_summary <- data.frame(
  Metric = c("Model Type", "Transformation", "Excluded Variables",
             "R-squared", "Adjusted R-squared", "AIC", "BIC", "Log-Likelihood", 
             "Number of Observations", "Dependent Variable", "Number of Regressors"),
  Value = c(
    "ARDL with Log Transformation",
    "Natural Log (ln)",
    paste(existing_exclude, collapse = ", "),
    round(summary(best_ardl)$r.squared, 4),
    round(summary(best_ardl)$adj.r.squared, 4),
    round(AIC(best_ardl), 2),
    round(BIC(best_ardl), 2),
    round(logLik(best_ardl)[1], 2),
    nobs(best_ardl),
    dependent_var,
    length(coef(best_ardl))
  )
)

# Sheet 2: Stationarity Tests
stationarity_sheet <- stationarity_results

# Sheet 3: Model Coefficients
coef_summary <- summary(best_ardl)$coefficients
coefficients_sheet <- data.frame(
  Variable = rownames(coef_summary),
  Coefficient = round(coef_summary[, "Estimate"], 6),
  Std_Error = round(coef_summary[, "Std. Error"], 6),
  t_value = round(coef_summary[, "t value"], 4),
  p_value = round(coef_summary[, "Pr(>|t|)"], 6),
  Significance = ifelse(coef_summary[, "Pr(>|t|)"] < 0.01, "***",
                        ifelse(coef_summary[, "Pr(>|t|)"] < 0.05, "**",
                               ifelse(coef_summary[, "Pr(>|t|)"] < 0.1, "*", "")))
)
rownames(coefficients_sheet) <- NULL

# Sheet 4: Long-run Coefficients
longrun_sheet <- lr_results

# Sheet 5: Bounds Test Results
tryCatch({
  bounds_test_result <- bounds_f_test(best_ardl, case = 3)
  
  if (!is.null(bounds_test_result$tab)) {
    bounds_tab <- bounds_test_result$tab
    
    bounds_sheet <- data.frame(
      Test = "Bounds F-test",
      F_Statistic = as.numeric(bounds_tab["statistic"]),
      Lower_Bound_I0_10pct = as.numeric(bounds_tab["L.10"]),
      Upper_Bound_I1_10pct = as.numeric(bounds_tab["U.10"]),
      Lower_Bound_I0_5pct = as.numeric(bounds_tab["L.05"]),
      Upper_Bound_I1_5pct = as.numeric(bounds_tab["U.05"]),
      Lower_Bound_I0_1pct = as.numeric(bounds_tab["L.01"]),
      Upper_Bound_I1_1pct = as.numeric(bounds_tab["U.01"])
    )
  } else {
    bounds_sheet <- data.frame(
      Test = "Bounds F-test",
      Note = "Bounds test results structure not as expected - check console output"
    )
  }
}, error = function(e) {
  cat("\nWarning: Could not extract bounds test for Excel. Check console output.\n")
  bounds_sheet <<- data.frame(
    Test = "Bounds F-test",
    Note = paste("Error extracting results:", e$message)
  )
})

# Sheet 6: Diagnostic Tests
diagnostic_sheet <- data.frame(
  Test = c("Breusch-Godfrey (Serial Correlation)", 
           "Breusch-Pagan (Heteroskedasticity)", 
           "RESET (Functional Form)",
           "Jarque-Bera (Normality)"),
  Statistic = c(
    round(bg_test$statistic, 4),
    round(bp_test$statistic, 4),
    round(reset_test$statistic, 4),
    round(jb_test$statistic, 4)
  ),
  P_Value = c(
    round(bg_test$p.value, 4),
    round(bp_test$p.value, 4),
    round(reset_test$p.value, 4),
    round(jb_test$p.value, 4)
  ),
  Interpretation = c(
    ifelse(bg_test$p.value > 0.05, "No serial correlation", "Serial correlation detected"),
    ifelse(bp_test$p.value > 0.05, "Homoskedastic", "Heteroskedastic"),
    ifelse(reset_test$p.value > 0.05, "Correct form", "Misspecification"),
    ifelse(jb_test$p.value > 0.05, "Normal", "Non-normal")
  )
)

# Sheet 7: Fitted Values and Residuals
fitted_residuals_sheet <- results_df

# Sheet 8: ECM Coefficients
ecm_summary <- summary(ecm_model)$coefficients
ecm_sheet <- data.frame(
  Variable = rownames(ecm_summary),
  Coefficient = round(ecm_summary[, "Estimate"], 6),
  Std_Error = round(ecm_summary[, "Std. Error"], 6),
  t_value = round(ecm_summary[, "t value"], 4),
  p_value = round(ecm_summary[, "Pr(>|t|)"], 6),
  Significance = ifelse(ecm_summary[, "Pr(>|t|)"] < 0.01, "***",
                        ifelse(ecm_summary[, "Pr(>|t|)"] < 0.05, "**",
                               ifelse(ecm_summary[, "Pr(>|t|)"] < 0.1, "*", "")))
)
rownames(ecm_sheet) <- NULL

# Create a list of all sheets
excel_output <- list(
  "Model_Summary" = model_summary,
  "Stationarity_Tests" = stationarity_sheet,
  "ARDL_Coefficients" = coefficients_sheet,
  "LongRun_Coefficients" = longrun_sheet,
  "Bounds_Test" = bounds_sheet,
  "Diagnostic_Tests" = diagnostic_sheet,
  "ECM_Coefficients" = ecm_sheet,
  "Fitted_and_Residuals" = fitted_residuals_sheet
)

# Save to Excel
write_xlsx(excel_output, "ARDL_Results_LogTransformed.xlsx")

cat("\n✓ All results saved to: ARDL_Results_LogTransformed.xlsx\n")
cat("\nThe Excel file contains 8 sheets:\n")
cat("  1. Model_Summary - Overall model fit statistics (includes transformation info)\n")
cat("  2. Stationarity_Tests - ADF test results for log-transformed variables\n")
cat("  3. ARDL_Coefficients - Short-run coefficients and significance\n")
cat("  4. LongRun_Coefficients - Long-run elasticities (% change interpretation)\n")
cat("  5. Bounds_Test - Cointegration test results\n")
cat("  6. Diagnostic_Tests - Serial correlation, heteroskedasticity, etc.\n")
cat("  7. ECM_Coefficients - Error correction model coefficients\n")
cat("  8. Fitted_and_Residuals - Both log and original scale predictions\n")

# Also save model object for future use
saveRDS(best_ardl, "ardl_model_log.rds")
cat("\n✓ Model object saved to: ardl_model_log.rds\n")

# ============================================================================
# 14. PLOTS
# ============================================================================

cat("\n============================================================================\n")
cat("STEP 14: GENERATING DIAGNOSTIC PLOTS\n")
cat("============================================================================\n")

# Set up plotting
pdf("ardl_diagnostics_log.pdf", width = 12, height = 10)
par(mfrow = c(3, 2))

# Plot 1: Actual vs Fitted (Log scale)
plot(results_df$Time, results_df$Actual_Log, type = "l", col = "blue", 
     main = "Actual vs Fitted log(M3)", xlab = "Time", ylab = "log(M3)",
     lwd = 2)
lines(results_df$Time, results_df$Fitted_Log, col = "red", lwd = 2)
legend("topleft", legend = c("Actual", "Fitted"), col = c("blue", "red"), lty = 1, lwd = 2)

# Plot 2: Actual vs Fitted (Original scale)
plot(results_df$Time, results_df$Actual_Original, type = "l", col = "blue", 
     main = "Actual vs Fitted M3 (Original Scale)", xlab = "Time", ylab = "M3",
     lwd = 2)
lines(results_df$Time, results_df$Fitted_Original, col = "red", lwd = 2)
legend("topleft", legend = c("Actual", "Fitted"), col = c("blue", "red"), lty = 1, lwd = 2)

# Plot 3: Residuals over time
plot(results_df$Time, results_df$Residuals, type = "l", 
     main = "Residuals over Time", xlab = "Time", ylab = "Residuals",
     col = "darkgreen", lwd = 1.5)
abline(h = 0, col = "red", lty = 2)

# Plot 4: Residuals histogram
hist(results_df$Residuals, breaks = 20, col = "lightblue", 
     main = "Distribution of Residuals", xlab = "Residuals", freq = FALSE)
lines(density(results_df$Residuals), col = "red", lwd = 2)
curve(dnorm(x, mean = mean(results_df$Residuals), sd = sd(results_df$Residuals)), 
      add = TRUE, col = "darkred", lwd = 2, lty = 2)
legend("topright", legend = c("Actual", "Normal"), col = c("red", "darkred"), 
       lty = c(1, 2), lwd = 2)

# Plot 5: Q-Q plot
qqnorm(results_df$Residuals, main = "Q-Q Plot of Residuals")
qqline(results_df$Residuals, col = "red", lwd = 2)

# Plot 6: Residuals vs Fitted
plot(results_df$Fitted_Log, results_df$Residuals, 
     main = "Residuals vs Fitted Values", 
     xlab = "Fitted log(M3)", ylab = "Residuals",
     pch = 20, col = "blue")
abline(h = 0, col = "red", lty = 2, lwd = 2)
lines(lowess(results_df$Fitted_Log, results_df$Residuals), col = "darkgreen", lwd = 2)

dev.off()
cat("\nDiagnostic plots saved to: ardl_diagnostics_log.pdf\n")

cat("\n============================================================================\n")
cat("ANALYSIS COMPLETE!\n")
cat("============================================================================\n")
cat("\n✓ Log transformation applied to all variables\n")
cat("✓ Excluded variables:", paste(existing_exclude, collapse = ", "), "\n")
cat("✓ Results interpreted as elasticities (% changes)\n")
cat("\nAll results have been saved to your working directory.\n")
cat("Review the outputs and diagnostic tests to validate the model.\n")
cat("\nIMPORTANT NOTES:\n")
cat("- All coefficients are now elasticities due to log-log specification\n")
cat("- Long-run coefficients show % change in M3 for 1% change in X\n")
cat("- Both log-scale and original-scale fitted values are provided\n")
cat("============================================================================\n")