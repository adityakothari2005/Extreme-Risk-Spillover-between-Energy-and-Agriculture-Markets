#############################################
#Copulas 
# Adds standard errors for copula parameters 
#############################################

# ---- INPUT (your Excel) ----
file_path <- "C:/Users/shwet/Downloads/Returns_Data  (1).xlsx"
sheet     <- NULL   # First sheet if NULL

# ---- OUTPUT FOLDER (unique & safe) ----
out_dir   <- "C:/Users/shwet/Documents/CoVaR_Results_AllPairs_11Nov2025"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
pairs_dir <- file.path(out_dir, "Copula_Tables_ByPair")
dir.create(pairs_dir, showWarnings = FALSE)
TS <- format(Sys.time(), "%Y%m%d_%H%M%S")

# ---- Packages ----
need <- c("readxl","forecast","MTS","urca","VineCopula","rugarch","fGarch",
          "timeDate","timeSeries","fBasics","FinTS","tseries","zoo")
to_install <- setdiff(need, rownames(installed.packages()))
if (length(to_install)) install.packages(to_install, dependencies = TRUE)

suppressPackageStartupMessages({
  library(readxl)
  library(forecast); library(MTS); library(urca); library(VineCopula)
  library(rugarch);  library(fGarch); library(timeDate); library(timeSeries)
  library(fBasics);  library(FinTS); library(tseries); library(zoo)
})

# ---- Read Excel & keep only ln-return columns ----
stopifnot(file.exists(file_path))
if (is.null(sheet)) sheet <- readxl::excel_sheets(file_path)[1]
raw <- as.data.frame(readxl::read_excel(file_path, sheet = sheet))
names(raw) <- make.names(names(raw), unique = TRUE)

ln_cols <- grep("ln", names(raw), ignore.case = TRUE, value = TRUE)
if (length(ln_cols) < 2) stop("Need at least two columns with 'ln' in their names.")
keep <- intersect(c("Date", ln_cols), names(raw))
dat  <- raw[, keep, drop = FALSE]

if ("Date" %in% names(dat)) {
  suppressWarnings({ if (!inherits(dat$Date, "Date")) dat$Date <- as.Date(dat$Date) })
}
num_cols <- setdiff(names(dat), "Date")
for (nm in num_cols) dat[[nm]] <- suppressWarnings(as.numeric(dat[[nm]]))

cat("✅ Using ln-return columns:\n"); print(num_cols)

# ---- Helpers: ARMA selection & GARCH fit ----
fit_arma <- function(series){
  series <- as.numeric(na.omit(series))
  best <- NULL; best_aic <- Inf
  for (p in 1:3) for (q in 1:3) {
    m <- tryCatch(Arima(series, order=c(p,0,q)), error=function(e) NULL)
    if (!is.null(m)) {
      a <- AIC(m)
      if (is.finite(a) && a < best_aic) { best <- m; best_aic <- a }
    }
  }
  if (is.null(best)) best <- Arima(series, order=c(1,0,1))
  list(best_model=best, aic=AIC(best))
}
fit_arma_garch <- function(series, p, q){
  spec <- ugarchspec(
    variance.model=list(model="sGARCH", garchOrder=c(1,1)),
    mean.model=list(armaOrder=c(p,q), include.mean=TRUE),
    distribution.model="std"
  )
  fit <- try(ugarchfit(spec=spec, data=as.numeric(series), solver="hybrid"), silent = TRUE)
  if (!inherits(fit,"try-error")) return(fit)
  # fallback: normal distribution
  spec2 <- ugarchspec(
    variance.model=list(model="sGARCH", garchOrder=c(1,1)),
    mean.model=list(armaOrder=c(p,q), include.mean=TRUE),
    distribution.model="norm"
  )
  ugarchfit(spec=spec2, data=as.numeric(series), solver="hybrid")
}

# ---- helper to extract standard errors robustly from BiCopEst object ----
extract_se <- function(cop_obj){
  # returns named numeric vector c(par_se=..., par2_se=...)
  if (is.null(cop_obj)) return(c(par_se = NA_real_, par2_se = NA_real_))
  # common fields:
  if (!is.null(cop_obj$se)) {
    s <- as.numeric(cop_obj$se)
    if (length(s) == 1) return(c(par_se = s, par2_se = NA_real_))
    if (length(s) >= 2) return(c(par_se = s[1], par2_se = s[2]))
  }
  if (!is.null(cop_obj$se.par)) {
    s <- as.numeric(cop_obj$se.par)
    if (length(s) == 1) return(c(par_se = s[1], par2_se = NA_real_))
    if (length(s) >= 2) return(c(par_se = s[1], par2_se = s[2]))
  }
  # sometimes a vcov matrix is provided
  if (!is.null(cop_obj$vcov) && is.matrix(cop_obj$vcov)) {
    diag_se <- tryCatch(sqrt(diag(cop_obj$vcov)), error=function(e) rep(NA_real_, ncol(cop_obj$vcov)))
    if (length(diag_se) >= 1) {
      if (length(diag_se) == 1) return(c(par_se = diag_se[1], par2_se = NA_real_))
      return(c(par_se = diag_se[1], par2_se = diag_se[2]))
    }
  }
  # sometimes 'se1' and 'se2'
  if (!is.null(cop_obj$se1) || !is.null(cop_obj$se2)) {
    s1 <- if (!is.null(cop_obj$se1)) as.numeric(cop_obj$se1) else NA_real_
    s2 <- if (!is.null(cop_obj$se2)) as.numeric(cop_obj$se2) else NA_real_
    return(c(par_se = s1, par2_se = s2))
  }
  # nothing found -> NA
  c(par_se = NA_real_, par2_se = NA_real_)
}

# ---- Run one pair X|Y ----
run_pair <- function(dat, pairX, pairY){
  x <- dat[[pairX]]; y <- dat[[pairY]]
  xy <- na.omit(cbind(x = as.numeric(x), y = as.numeric(y)))
  x <- xy[,1]; y <- xy[,2]
  if (length(x) < 30) warning(sprintf("Pair %s|%s has <30 obs; results may be unstable.", pairX, pairY))
  
  arma1 <- fit_arma(x); arma2 <- fit_arma(y)
  ord1 <- c(arimaorder(arma1$best_model)[1], arimaorder(arma1$best_model)[3])
  ord2 <- c(arimaorder(arma2$best_model)[1], arimaorder(arma2$best_model)[3])
  
  g1 <- fit_arma_garch(x, ord1[1], ord1[2])
  g2 <- fit_arma_garch(y, ord2[1], ord2[2])
  
  resid1 <- as.numeric(residuals(g1, standardize=TRUE))
  resid2 <- as.numeric(residuals(g2, standardize=TRUE))
  mean1 <- mean(resid1, na.rm=TRUE); sd1 <- sd(resid1, na.rm=TRUE)
  mean2 <- mean(resid2, na.rm=TRUE); sd2 <- sd(resid2, na.rm=TRUE)
  nu1 <- suppressWarnings(as.numeric(coef(g1)[["shape"]]))
  nu2 <- suppressWarnings(as.numeric(coef(g2)[["shape"]]))
  if (!is.finite(nu1)) nu1 <- 8
  if (!is.finite(nu2)) nu2 <- 8
  pit1 <- as.numeric(pstd(resid1, mean1, sd1, nu1))
  pit2 <- as.numeric(pstd(resid2, mean2, sd2, nu2))
  ok <- which(is.finite(pit1) & is.finite(pit2))
  pit1 <- pit1[ok]; pit2 <- pit2[ok]
  
  fits <- list(
    Gaussian  = try(BiCopEst(pit1, pit2, family = 1, se = TRUE), silent=TRUE),
    Student_t = try(BiCopEst(pit1, pit2, family = 2, se = TRUE), silent=TRUE),
    Clayton   = try(BiCopEst(pit1, pit2, family = 3, se = TRUE), silent=TRUE),
    Gumbel    = try(BiCopEst(pit1, pit2, family = 4, se = TRUE), silent=TRUE),
    Frank     = try(BiCopEst(pit1, pit2, family = 5, se = TRUE), silent=TRUE),
    SJC       = try(BiCopEst(pit1, pit2, family = 9, se = TRUE), silent=TRUE)
  )
  fits <- Filter(function(obj) !inherits(obj,"try-error"), fits)
  
  if (!length(fits)) {
    res_tbl <- data.frame(Copula=c("Gaussian","Student_t","Clayton","Gumbel","Frank","SJC"),
                          par=NA, par2=NA, par_se=NA, par2_se=NA, lowerTail=NA, upperTail=NA, logLik=NA, AIC=NA, BIC=NA)
  } else {
    res_rows <- lapply(names(fits), function(nm){
      cpl <- fits[[nm]]
      ses <- extract_se(cpl)
      data.frame(Copula=nm,
                 par=if (!is.null(cpl$par)) round(cpl$par,4) else NA,
                 par2=if (!is.null(cpl$par2)) round(cpl$par2,4) else NA,
                 par_se = if (!is.na(ses["par_se"])) round(as.numeric(ses["par_se"]),4) else NA,
                 par2_se = if (!is.na(ses["par2_se"])) round(as.numeric(ses["par2_se"]),4) else NA,
                 lowerTail=ifelse(is.null(cpl$taildep$lower), NA, round(cpl$taildep$lower,4)),
                 upperTail=ifelse(is.null(cpl$taildep$upper), NA, round(cpl$taildep$upper,4)),
                 logLik=if (!is.null(cpl$logLik)) round(cpl$logLik,4) else NA,
                 AIC=if (!is.null(cpl$AIC)) round(cpl$AIC,4) else NA,
                 BIC=if (!is.null(cpl$BIC)) round(cpl$BIC,4) else NA,
                 stringsAsFactors = FALSE)
    })
    res_tbl <- do.call(rbind, res_rows)
  }
  
  best_name <- if (all(is.na(res_tbl$AIC))) res_tbl$Copula[1] else res_tbl$Copula[which.min(res_tbl$AIC)]
  list(table = res_tbl, best = best_name)
}

# ---- Run ALL ordered pairs ----
pairs <- expand.grid(X = num_cols, Y = num_cols, stringsAsFactors = FALSE)
pairs <- pairs[pairs$X != pairs$Y, , drop = FALSE]

summary_rows <- list()
for (i in seq_len(nrow(pairs))) {
  pairX <- pairs$X[i]; pairY <- pairs$Y[i]
  cat(sprintf("[%d/%d] %s | %s ...\n", i, nrow(pairs), pairX, pairY))
  ans <- run_pair(dat, pairX, pairY)
  fname <- file.path(pairs_dir, sprintf("Copulas_%s_given_%s.csv", pairX, pairY))
  if (file.exists(fname)) file.remove(fname)
  write.csv(ans$table, fname, row.names = FALSE)
  summary_rows[[length(summary_rows)+1]] <- data.frame(
    X = pairX, Y = pairY, BestCopula = ans$best, stringsAsFactors = FALSE
  )
}

# ---- Master summary ----
master <- do.call(rbind, summary_rows)
master_csv <- file.path(out_dir, paste0("Copula_best_by_pair_ln_", TS, ".csv"))
write.csv(master, master_csv, row.names = FALSE)

cat("\n✅ DONE.\n")
cat("Per-pair copula tables → ", pairs_dir, "\n")
cat("Master best-copula file → ", master_csv, "\n")
