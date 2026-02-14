########################################################################
# Pairwise Granger causality table for all ln-return columns
# Input: Excel file with ln-return columns (detects columns containing "ln")
# Output: CSV + text table with F-statistic, p-value, chosen lag, and decision
########################################################################

# -------- USER OPTIONS (change these paths) ----------
file_path <- "C:/Users/shwet/Downloads/Returns_Data  (1).xlsx"  # <- your file
sheet     <- NULL    # NULL -> first sheet
out_dir   <- "C:/Users/shwet/Documents/Granger_pairwise_all_ln"   # <- where outputs go
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

# Analysis options
alpha        <- 0.05   # significance level
use_auto_lag <- TRUE   # if TRUE: choose lag by AIC up to max_lag
max_lag      <- 4      # maximum lag to consider when auto-selecting
fixed_lag    <- 2      # if use_auto_lag = FALSE, this lag will be used
min_obs      <- 10     # minimal complete-case observations to attempt a test

# -------- packages --------
need <- c("readxl", "lmtest", "vars", "tseries")
to_install <- setdiff(need, rownames(installed.packages()))
if (length(to_install)) install.packages(to_install, dependencies = TRUE)

library(readxl)
library(lmtest)
library(vars)
library(tseries)

# -------- read data & detect ln columns --------
stopifnot(file.exists(file_path))
if (is.null(sheet)) sheet <- readxl::excel_sheets(file_path)[1]
raw <- as.data.frame(readxl::read_excel(file_path, sheet = sheet))
names(raw) <- make.names(names(raw), unique = TRUE)

ln_cols <- grep("ln", names(raw), ignore.case = TRUE, value = TRUE)
if (length(ln_cols) < 2) stop("Need at least two columns with 'ln' in their names.")
cat("Detected ln-return columns (will test all ordered pairs):\n")
print(ln_cols)

# coerce to numeric (safely)
dat <- raw[, ln_cols, drop = FALSE]
for (nm in names(dat)) dat[[nm]] <- suppressWarnings(as.numeric(dat[[nm]]))

# -------- helper: auto-lag selection by AIC for a pair of series --------
choose_lag_auto <- function(x, y, max.lag = 4) {
  # x and y must be numeric vectors aligned (no NAs)
  xy <- cbind(x = as.numeric(x), y = as.numeric(y))
  n <- nrow(xy)
  if (n < (max.lag + 5)) {
    # too short to reliably estimate many lags -> fallback to small lag
    return(max(1, min(2, floor(n/10))))
  }
  # Use VARselect on the combined series
  sel <- tryCatch(VARselect(xy, lag.max = max.lag, type = "const"),
                  error = function(e) NULL)
  if (is.null(sel)) return(max(1, min(2, floor(n/10))))
  # choose AIC(n) (you can switch to SC(n) / BIC if you prefer)
  as.integer(sel$selection["AIC(n)"])
}

# -------- run granger test for a given ordered pair X -> Y --------
run_granger_pair <- function(x_series, y_series, lag_use) {
  # grangertest expects formula y ~ x; align as data.frame with no NAs
  df <- data.frame(y = as.numeric(y_series), x = as.numeric(x_series))
  df <- na.omit(df)
  if (nrow(df) < max(5, lag_use + 2)) {
    return(list(fstat = NA_real_, pval = NA_real_, nobs = nrow(df),
                note = "too few obs"))
  }
  # run test
  gt <- tryCatch(grangertest(y ~ x, order = lag_use, data = df),
                 error = function(e) e)
  if (inherits(gt, "error")) {
    # try alternative signature (some versions accept grangertest(y, x, order))
    gt2 <- tryCatch(grangertest(df$y, df$x, order = lag_use), error = function(e) e)
    if (inherits(gt2, "error")) return(list(fstat = NA_real_, pval = NA_real_,
                                            nobs = nrow(df),
                                            note = paste0("error: ", conditionMessage(gt))))
    gt <- gt2
  }
  # extract F and p-value from the second row
  # many lmtest versions return a data.frame with row 1 and 2; take row 2
  fstat <- NA_real_; pval <- NA_real_
  if (is.data.frame(gt) || is.matrix(gt)) {
    # typical names: "F" and "Pr(>F)"
    if ("F" %in% colnames(gt)) fstat <- as.numeric(gt[2, "F"])
    if ("Pr(>F)" %in% colnames(gt)) pval <- as.numeric(gt[2, "Pr(>F)"])
    # fallback: pick numeric columns
    if (is.na(fstat) || is.na(pval)) {
      numcols <- which(sapply(gt, is.numeric))
      vals <- as.numeric(gt[2, numcols])
      if (length(vals) >= 2) { fstat <- vals[1]; pval <- vals[2] }
    }
  }
  list(fstat = fstat, pval = pval, nobs = nrow(df), note = NA_character_)
}

# -------- run over all ordered pairs --------
results <- data.frame(
  X = character(), Y = character(), lag = integer(),
  n_obs = integer(), F_statistic = numeric(), p_value = numeric(),
  Result = character(), Note = character(), stringsAsFactors = FALSE
)

pairs <- expand.grid(X = ln_cols, Y = ln_cols, stringsAsFactors = FALSE)
pairs <- pairs[pairs$X != pairs$Y, , drop = FALSE]

for (k in seq_len(nrow(pairs))) {
  Xn <- pairs$X[k]; Yn <- pairs$Y[k]
  cat(sprintf("[%d/%d] Testing %s -> %s\n", k, nrow(pairs), Xn, Yn))
  # align complete cases for the pair
  xy <- na.omit(cbind(x = dat[[Xn]], y = dat[[Yn]]))
  nobs <- nrow(xy)
  if (nobs < min_obs) {
    results <- rbind(results, data.frame(X = Xn, Y = Yn, lag = NA_integer_,
                                         n_obs = nobs, F_statistic = NA_real_,
                                         p_value = NA_real_, Result = "Too few obs",
                                         Note = "Insufficient complete cases", stringsAsFactors = FALSE))
    next
  }
  # choose lag
  if (use_auto_lag) {
    lag_use <- tryCatch(choose_lag_auto(xy[, "x"], xy[, "y"], max.lag = max_lag),
                        error = function(e) { warning(e); fixed_lag })
    if (!is.finite(lag_use) || lag_use < 1) lag_use <- fixed_lag
  } else {
    lag_use <- fixed_lag
  }
  # run granger
  gt_res <- run_granger_pair(xy[, "x"], xy[, "y"], lag_use)
  fstat <- gt_res$fstat; pval <- gt_res$pval; note <- gt_res$note
  res_label <- if (!is.na(pval) && pval < alpha) "Reject H0" else if (!is.na(pval)) "Fail to Reject H0" else "NA"
  results <- rbind(results, data.frame(
    X = Xn, Y = Yn, lag = as.integer(lag_use), n_obs = as.integer(nobs),
    F_statistic = fstat, p_value = pval, Result = res_label, Note = ifelse(is.na(note), "", note),
    stringsAsFactors = FALSE
  ))
}

# -------- Save outputs --------
ts <- format(Sys.time(), "%Y%m%d_%H%M%S")
csv_out <- file.path(out_dir, paste0("Granger_pairwise_ln_returns_full_", ts, ".csv"))
write.csv(results, csv_out, row.names = FALSE)
cat("Saved CSV to:", csv_out, "\n")

txt_out <- file.path(out_dir, paste0("Granger_pairwise_ln_returns_full_", ts, ".txt"))
sink(txt_out)
cat("Pairwise Granger causality results\n")
cat("File:", file_path, "\n")
cat("Sheet:", sheet, "\n\n")
print(results, row.names = FALSE)
sink()
cat("Saved text summary to:", txt_out, "\n")

# show head for quick check
print(head(results, 20))
cat("\nDone. Total pairs tested:", nrow(results), "\n")
