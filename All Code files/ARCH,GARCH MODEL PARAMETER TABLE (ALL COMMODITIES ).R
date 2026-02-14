###############################################################################
# ARMA + GARCH (with fallback) for all ln-return columns
# OUTPUT: Single Excel with Estimates + Standard Errors for every parameter
###############################################################################

library(readxl)
library(forecast)
library(rugarch)
library(openxlsx)

# ---------------- Paths ----------------
file_path <- "C:/Users/shwet/Downloads/Returns_Data  (1).xlsx"
out_dir   <- "C:/Users/shwet/Documents/GARCH_All_Comm_SEs"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
out_xlsx  <- file.path(out_dir, paste0("GARCH_Params_with_SEs_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".xlsx"))

# ---------------- Load Data ----------------
dat <- read_excel(file_path)
names(dat) <- make.names(names(dat), unique = TRUE)

ln_cols <- grep("ln", names(dat), ignore.case = TRUE, value = TRUE)
cat("Detected ln columns:\n"); print(ln_cols)

for (nm in ln_cols) dat[[nm]] <- suppressWarnings(as.numeric(dat[[nm]]))

# ---------------- Helper Functions ----------------
safe_arma_select <- function(series){
  s <- na.omit(series)
  if (length(s) < 10) return(NULL)
  best_aic <- Inf; best_fit <- NULL; best_order <- c(1,0)
  
  for (p in 0:3) for (q in 0:3) {
    if (p==0 && q==0) next
    fit <- try(Arima(s, order=c(p,0,q)), silent = TRUE)
    if (!inherits(fit,"try-error")) {
      aic <- AIC(fit)
      if (is.finite(aic) && aic < best_aic) {
        best_aic <- aic; best_fit <- fit; best_order <- c(p,q)
      }
    }
  }
  list(order = best_order)
}

fit_garch <- function(series, p, q){
  dist_list <- c("std","norm")
  model_list <- c("gjrGARCH","sGARCH")
  solver_list <- c("hybrid","nlminb")
  
  for (model in model_list) {
    for (dist in dist_list) {
      for (solv in solver_list) {
        spec <- ugarchspec(
          variance.model = list(model=model, garchOrder=c(1,1)),
          mean.model = list(armaOrder=c(p,q), include.mean=TRUE),
          distribution.model = dist
        )
        fit <- try(ugarchfit(spec=spec, data=series, solver=solv), silent=TRUE)
        if (!inherits(fit,"try-error")) {
          return(fit)
        }
      }
    }
  }
  return(NULL)
}

extract_params <- function(fit){
  if (is.null(fit)) return(NULL)
  cf <- coef(fit)
  se <- try(sqrt(diag(vcov(fit))), silent=TRUE)
  if (inherits(se,"try-error")) se <- rep(NA, length(cf))
  
  data.frame(
    Parameter = names(cf),
    Estimate  = cf,
    StdError  = se,
    row.names = NULL
  )
}

# ---------------- Master Parameter List ----------------
all_params <- c(
  "phi0","phi1","phi2","phi3",
  "gamma1","gamma2","gamma3",
  "alpha0","alpha1","beta1",
  "eta","nu",
  "n_obs","note"
)

# Matrices: Estimates & SEs
Estimates <- matrix(NA, nrow=length(all_params), ncol=length(ln_cols),
                    dimnames=list(all_params, ln_cols))
SEs       <- matrix(NA, nrow=length(all_params), ncol=length(ln_cols),
                    dimnames=list(all_params, ln_cols))

# ---------------- MAIN LOOP ----------------
for (nm in ln_cols) {
  cat("\nProcessing:", nm, "\n")
  s <- as.numeric(dat[[nm]])
  s <- s[is.finite(s)]
  n_obs <- length(s)
  
  Estimates["n_obs", nm] <- n_obs
  if (n_obs < 20) {
    Estimates["note", nm] <- "too_few_obs"
    next
  }
  
  # ARMA Selection
  arma <- safe_arma_select(s)
  if (is.null(arma)) { p <- 1; q <- 0 } else { p <- arma$order[1]; q <- arma$order[2] }
  
  # GARCH Fit
  fit <- fit_garch(s, p, q)
  if (is.null(fit)) {
    Estimates["note", nm] <- "fit_failed"
    next
  }
  
  # Extract Coeffs + SEs
  ptab <- extract_params(fit)
  
  # Map parameters
  mapper <- function(param) {
    idx <- which(ptab$Parameter == param)
    if (length(idx)==0) return(c(NA, NA))
    c(ptab$Estimate[idx], ptab$StdError[idx])
  }
  
  # Fill Table
  list_params <- list(
    phi0=c("mu","intercept"),
    phi1="ar1",
    phi2="ar2",
    phi3="ar3",
    gamma1="ma1",
    gamma2="ma2",
    gamma3="ma3",
    alpha0="omega",
    alpha1="alpha1",
    beta1 ="beta1",
    eta   =c("gamma","gamma1","asymmetry","eta"),
    nu    ="shape"
  )
  
  for (pr in names(list_params)) {
    candidates <- list_params[[pr]]
    val <- NA; err <- NA
    
    for (cnd in candidates) {
      tmp_idx <- which(ptab$Parameter == cnd)
      if (length(tmp_idx)==1) {
        val <- ptab$Estimate[tmp_idx]
        err <- ptab$StdError[tmp_idx]
        break
      }
    }
    Estimates[pr, nm] <- val
    SEs[pr, nm]       <- err
  }
  
  Estimates["note", nm] <- "ok"
}

# ---------------- BUILD FINAL COLUMN-FORM EXCEL ----------------
final_df <- data.frame(Parameter = all_params)

for (nm in ln_cols) {
  final_df[[paste0(nm,"_Est")]] <- Estimates[, nm]
  final_df[[paste0(nm,"_SE")]]  <- SEs[, nm]
}

wb <- createWorkbook()
addWorksheet(wb, "GARCH_Parameters")
writeData(wb, "GARCH_Parameters", final_df)
saveWorkbook(wb, out_xlsx, overwrite = TRUE)

cat("\n✔ DONE. Excel saved at:\n", out_xlsx, "\n")
