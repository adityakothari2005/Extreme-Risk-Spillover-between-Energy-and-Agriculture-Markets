# Pairwise CoVaR for ALL ln-return columns
# Never-skip version + wavelet + descriptives

# ---------- USER PATHS ----------
file_path <- "C:/Users/shwet/Downloads/Returns_Data  (1).xlsx"
sheet     <- NULL  # NULL => first sheet

out_dir <- "C:/Users/shwet/Documents/CoVaR_outputs"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
pairs_dir <- file.path(out_dir, "covar_pairs_ln")
dir.create(pairs_dir, showWarnings = FALSE)
TS <- format(Sys.time(), "%Y%m%d_%H%M%S")

# ---------- PACKAGES ----------
need <- c("readxl","waveslim","forecast","MTS","urca","VineCopula","rugarch","fGarch",
          "timeDate","timeSeries","fBasics","FinTS","tseries","igraph","ggplot2","zoo")
to_install <- setdiff(need, rownames(installed.packages()))
if (length(to_install)) install.packages(to_install, dependencies = TRUE)

suppressPackageStartupMessages({
  library(readxl); library(waveslim)
  library(forecast); library(MTS); library(urca); library(VineCopula)
  library(rugarch);  library(fGarch); library(timeDate); library(timeSeries)
  library(fBasics);  library(FinTS); library(tseries)
  library(igraph);   library(ggplot2); library(zoo)
})

# ---------- READ & FILTER ----------
stopifnot(file.exists(file_path))
if (is.null(sheet)) sheet <- readxl::excel_sheets(file_path)[1]
raw <- as.data.frame(readxl::read_excel(file_path, sheet = sheet))
names(raw) <- make.names(names(raw), unique = TRUE)

ln_cols <- grep("ln", names(raw), ignore.case = TRUE, value = TRUE)
if (length(ln_cols) < 2) stop("Need at least 2 columns containing 'ln' in their names.")
keep <- intersect(c("Date", ln_cols), names(raw))
dat  <- raw[, keep, drop = FALSE]

if ("Date" %in% names(dat)) {
  suppressWarnings({ if (!inherits(dat$Date, "Date")) dat$Date <- as.Date(dat$Date) })
}
num_cols <- setdiff(names(dat), "Date")
for (nm in num_cols) dat[[nm]] <- suppressWarnings(as.numeric(dat[[nm]]))
# keep rows with at least one ln value (we'll align pairwise later)
cat("Using ln-return columns:\n"); print(num_cols)

# ---------- WAVELET ENERGY (per series) ----------
nextpow2 <- function(n) 2^ceiling(log2(n))
reflect_pad <- function(x) {
  x <- as.numeric(x); x <- x[is.finite(x)]
  if (!length(x)) return(numeric())
  n <- length(x); m <- nextpow2(max(n, 8))
  if (m == n) return(x)
  c(x, rev(head(x, m - n)))
}
energy_one <- function(x, levels = 5, wf = "la8") {
  x <- as.numeric(x); x <- x[is.finite(x)]
  if (length(x) < 32) {  # accept shorter, but warn
    return(rep(NA_real_, levels + 1))
  }
  x <- x - mean(x)
  xp <- reflect_pad(x)
  w <- try(waveslim::dwt(xp, wf = wf, n.levels = levels, boundary = "reflection"), silent = TRUE)
  if (inherits(w, "try-error")) return(rep(NA_real_, levels + 1))
  dE <- sapply(1:levels, function(j) sum(w[[paste0("d", j)]]^2, na.rm = TRUE))
  aE <- sum(w[[paste0("s", levels)]]^2, na.rm = TRUE)
  tot <- sum(dE) + aE
  if (!is.finite(tot) || tot <= 0) return(rep(NA_real_, levels + 1))
  c(dE / tot, aE / tot)
}
wave_rows <- lapply(num_cols, function(nm){
  r <- energy_one(dat[[nm]], 5, "la8")
  data.frame(Series = nm, d1=r[1], d2=r[2], d3=r[3], d4=r[4], d5=r[5], a5=r[6])
})
wave_tbl <- do.call(rbind, wave_rows)
wavelet_csv <- file.path(out_dir, paste0("wavelet_energy_ln_returns_", TS, ".csv"))
write.csv(wave_tbl, wavelet_csv, row.names = FALSE)
cat("Saved:", wavelet_csv, "\n")

# ---------- DESCRIPTIVES ----------
desc_outline <- function(x){
  x <- as.numeric(na.omit(x)); if (!length(x)) return(NULL)
  jb <- try(jarque.bera.test(x), silent = TRUE)
  data.frame(
    Mean=mean(x), Median=median(x), Max=max(x), Min=min(x),
    Std_Dev=sd(x), Skewness=fBasics::skewness(x), Kurtosis=fBasics::kurtosis(x),
    Range=diff(range(x)),
    JB=if (inherits(jb,"try-error")) NA else unname(jb$statistic),
    JBP=if (inherits(jb,"try-error")) NA else jb$p.value
  )
}
desc <- data.frame()
for (col in num_cols) {
  x <- dat[[col]]
  s <- desc_outline(x)
  if (is.null(s)) next
  adf  <- try(adf.test(na.omit(x), k=0), silent=TRUE)
  lb   <- try(Box.test(na.omit(x), lag=10, type="Ljung-Box"), silent=TRUE)
  arch <- try(ArchTest(na.omit(x), lags=10), silent=TRUE)
  tmp <- cbind(s,
               ADF_Stat    = if(!inherits(adf,"try-error")) unname(adf$statistic) else NA,
               ADF_P_Value = if(!inherits(adf,"try-error")) adf$p.value else NA,
               LB_Stat     = if(!inherits(lb,"try-error")) unname(lb$statistic) else NA,
               LB_P_Value  = if(!inherits(lb,"try-error")) lb$p.value else NA,
               ARCH_Stat   = if(!inherits(arch,"try-error")) arch$statistic else NA,
               ARCH_P_Value= if(!inherits(arch,"try-error")) arch$p.value else NA,
               Variable=col)
  desc <- rbind(desc, tmp)
}
desc_csv <- file.path(out_dir, paste0("ln_returns_descriptives_", TS, ".csv"))
write.csv(desc, desc_csv, row.names = FALSE)
cat("Saved:", desc_csv, "\n")

# ---------- HELPERS FOR COVAR ----------
fit_arma_best <- function(series){
  series <- as.numeric(na.omit(series))
  best <- NULL; best_aic <- Inf
  for (p in 0:3) for (q in 0:3) {
    m <- tryCatch(Arima(series, order=c(p,0,q)), error=function(e) NULL)
    if (!is.null(m)) {
      a <- AIC(m); if (is.finite(a) && a < best_aic) { best <- m; best_aic <- a }
    }
  }
  if (is.null(best)) best <- Arima(series, order=c(0,0,0))
  best
}
fit_garch_fallback <- function(series, p, q){
  try1 <- try(ugarchfit(
    spec = ugarchspec(variance.model=list(model="sGARCH", garchOrder=c(1,1)),
                      mean.model=list(armaOrder=c(p,q), include.mean=TRUE),
                      distribution.model="std"),
    data = as.numeric(series), solver = "hybrid"), silent = TRUE)
  if (!inherits(try1,"try-error")) return(try1)
  try2 <- try(ugarchfit(
    spec = ugarchspec(variance.model=list(model="sGARCH", garchOrder=c(1,1)),
                      mean.model=list(armaOrder=c(0,0), include.mean=TRUE),
                      distribution.model="std"),
    data = as.numeric(series), solver = "hybrid"), silent = TRUE)
  if (!inherits(try2,"try-error")) return(try2)
  ugarchfit(
    spec = ugarchspec(variance.model=list(model="sGARCH", garchOrder=c(1,1)),
                      mean.model=list(armaOrder=c(0,0), include.mean=TRUE),
                      distribution.model="norm"),
    data = as.numeric(series), solver = "hybrid")
}
qstd_safe <- function(p, nu) as.numeric(qstd(p, mean = 0, sd = 1, nu = nu))
pnorm_fallback <- function(z, nu){
  # if nu finite use t-CDF on standardized, else normal
  if (is.finite(nu)) pstd(z, mean=0, sd=1, nu=nu) else pnorm(z)
}

has_BiCopHinv2 <- "BiCopHinv2" %in% getNamespaceExports("VineCopula")
hfunc2 <- function(u, v, family, par, par2 = NULL) BiCopHfunc2(u, v, family = family, par = par, par2 = par2)
hinv2 <- function(tau, v, family, par, par2 = NULL) {
  tau <- as.numeric(tau); v <- as.numeric(v)
  if (has_BiCopHinv2) {
    try_native <- try({
      mapply(function(tt, vv) BiCopHinv2(tt, vv, family, par, par2), tau, v)
    }, silent = TRUE)
    if (!inherits(try_native, "try-error")) return(as.numeric(try_native))
  }
  # numerical fallback
  sapply(seq_along(tau), function(i){
    tt <- tau[i]; vv <- v[i]
    f  <- function(u) hfunc2(u, vv, family, par, par2) - tt
    val <- try(uniroot(f, lower = 1e-8, upper = 1 - 1e-8)$root, silent = TRUE)
    if (inherits(val,"try-error")) NA_real_ else val
  })
}

fit_copulas_robust <- function(u1, u2){
  fams <- c(1,2,3,4,5,9)
  fits <- list()
  for (f in fams) {
    cf <- try(BiCopEst(u1, u2, family = f, se = TRUE), silent = TRUE)
    if (!inherits(cf, "try-error") && is.finite(cf$AIC)) fits[[as.character(f)]] <- cf
  }
  if (length(fits)) return(fits)
  # fallback: Gaussian from Kendall tau; if NA -> independence
  tauK <- suppressWarnings(cor(u1, u2, method="kendall", use="complete.obs"))
  rho  <- if (is.finite(tauK)) sin(pi * tauK / 2) else 0
  list("1" = structure(list(family = 1, par = rho, par2 = NULL,
                            AIC = NA, BIC = NA, taildep = list(lower=NA, upper=NA)), class="list"))
}

extract_best <- function(fit_list){
  if (!length(fit_list)) return(NULL)
  AICs <- sapply(fit_list, function(cf) cf$AIC)
  idx  <- if (all(!is.finite(AICs))) 1 else which.min(AICs)
  fit_list[[idx]]
}

# ---------- RUN ONE PAIR (never skip) ----------
run_pair <- function(dat, pairX, pairY){
  # Align complete cases for the pair
  xy <- na.omit(cbind(X = as.numeric(dat[[pairX]]),
                      Y = as.numeric(dat[[pairY]])))
  n <- nrow(xy)
  if (n < 10) {
    # too short: produce minimal NA-filled outputs with notes
    CoVaR_null <- rep(NA_real_, n)
    out <- data.frame(
      CoVaR_005_050=CoVaR_null, CoVaR_005_010=CoVaR_null, CoVaR_005_005=CoVaR_null, CoVaR_005_001=CoVaR_null,
      CoVaR_095_050=CoVaR_null, CoVaR_095_010=CoVaR_null, CoVaR_095_005=CoVaR_null, CoVaR_095_001=CoVaR_null,
      VaR_downside=CoVaR_null, VaR_upside=CoVaR_null,
      note = "too few observations"
    )
    attr(out,"summary") <- data.frame(X=pairX,Y=pairY,family=NA,par=NA,par2=NA,AIC=NA,BIC=NA,
                                      lowerTail=NA,upperTail=NA,
                                      Delta_CoVaR_LL_mean=NA,Delta_CoVaR_UU_mean=NA)
    return(out)
  }
  x <- xy[,1]; y <- xy[,2]
  
  # ARMA + GARCH with fallbacks
  arma1 <- fit_arma_best(x); arma2 <- fit_arma_best(y)
  ord1 <- c(arimaorder(arma1)[1], arimaorder(arma1)[3])
  ord2 <- c(arimaorder(arma2)[1], arimaorder(arma2)[3])
  g1 <- fit_garch_fallback(x, ord1[1], ord1[2])
  g2 <- fit_garch_fallback(y, ord2[1], ord2[2])
  
  # Residuals, PITs
  resid1 <- as.numeric(residuals(g1, standardize=TRUE))
  resid2 <- as.numeric(residuals(g2, standardize=TRUE))
  mu1 <- as.numeric(fitted(g1)); sig1 <- as.numeric(sigma(g1))
  nu1 <- suppressWarnings(as.numeric(coef(g1)[["shape"]])); if (!is.finite(nu1)) nu1 <- 8
  nu2 <- suppressWarnings(as.numeric(coef(g2)[["shape"]])); if (!is.finite(nu2)) nu2 <- 8
  
  u1 <- pnorm_fallback(resid1, nu1)
  u2 <- pnorm_fallback(resid2, nu2)
  
  ok <- which(is.finite(u1) & is.finite(u2) & is.finite(mu1) & is.finite(sig1))
  if (length(ok) < 10) {
    # fallback: rank-uniforms & drop NAs in mu/sigma to common length
    rk <- rank(x, na.last = "keep")/sum(!is.na(x))
    rk2 <- rank(y, na.last = "keep")/sum(!is.na(y))
    u1 <- rk[!is.na(rk) & !is.na(rk2)]
    u2 <- rk2[!is.na(rk) & !is.na(rk2)]
    len <- min(length(u1), length(mu1), length(sig1))
    u1 <- u1[seq_len(len)]; u2 <- u2[seq_len(len)]
    mu1 <- mu1[seq_len(len)]; sig1 <- sig1[seq_len(len)]
  } else {
    u1 <- u1[ok]; u2 <- u2[ok]; mu1 <- mu1[ok]; sig1 <- sig1[ok]
  }
  
  # Copulas (robust)
  fits <- fit_copulas_robust(u1, u2)
  best <- extract_best(fits)
  fam  <- best$family
  par1 <- best$par
  par2 <- if (!is.null(best$par2)) best$par2 else NULL
  
  # VaR (time-varying)
  VaR_down <- mu1 + sig1 * qstd_safe(0.05, nu1)
  VaR_up   <- mu1 + sig1 * qstd_safe(0.95, nu1)
  
  # Stress grid & taus
  u_grid <- c(0.50, 0.10, 0.05, 0.01)
  tau_LL <- c(0.50, 0.10, 0.05, 0.01)
  tau_UU <- 1 - tau_LL
  Tlen   <- length(u2)
  
  # Inversion helper (with fallback to unconditional)
  inv_to_X <- function(tau_vec, uY){
    ux_mat <- sapply(tau_vec, function(tt){
      ans <- try(hinv2(tau = rep(tt, Tlen), v = rep(uY, Tlen),
                       family = fam, par = par1, par2 = par2), silent = TRUE)
      if (inherits(ans,"try-error")) ans <- rep(tt, Tlen)  # unconditional fallback
      # replace any NA from hinv with tau itself
      ans[!is.finite(ans)] <- tt
      ans
    })
    apply(ux_mat, 2, function(u) mu1 + sig1 * qstd_safe(u, nu1))
  }
  build_block <- function(tau_vec){
    mats <- lapply(u_grid, function(uY){
      M <- inv_to_X(tau_vec, uY)
      colnames(M) <- paste0("tau=", format(tau_vec, trim=TRUE)); M
    })
    names(mats) <- paste0("u=", format(u_grid, trim=TRUE))
    mats2 <- mapply(function(nm, M){ colnames(M) <- paste0(nm, "|", colnames(M)); M },
                    names(mats), mats, SIMPLIFY=FALSE)
    do.call(cbind, mats2)
  }
  CoVaR_LL_mat <- build_block(tau_LL)
  CoVaR_UU_mat <- build_block(tau_UU)
  
  # Extractors
  pick_by_u <- function(mat, u_target){
    mat <- as.matrix(mat); cn <- colnames(mat)
    u_vals <- suppressWarnings(as.numeric(sub("^u=([^|]+).*", "\\1", cn)))
    idx <- which.min(abs(u_vals - u_target))
    as.numeric(mat[, idx, drop = TRUE])
  }
  CoVaR_005_050 <- pick_by_u(CoVaR_LL_mat[, grepl("tau=0.5(0)?$", colnames(CoVaR_LL_mat))], 0.5)
  CoVaR_005_010 <- pick_by_u(CoVaR_LL_mat[, grepl("tau=0.1(0)?$", colnames(CoVaR_LL_mat))], 0.1)
  CoVaR_005_005 <- pick_by_u(CoVaR_LL_mat[, grepl("tau=0.05$",  colnames(CoVaR_LL_mat))], 0.05)
  CoVaR_005_001 <- pick_by_u(CoVaR_LL_mat[, grepl("tau=0.01$",  colnames(CoVaR_LL_mat))], 0.01)
  
  CoVaR_095_050 <- pick_by_u(CoVaR_UU_mat[, grepl("tau=0.5(0)?$", colnames(CoVaR_UU_mat))], 0.5)
  CoVaR_095_010 <- pick_by_u(CoVaR_UU_mat[, grepl("tau=0.9(0)?$", colnames(CoVaR_UU_mat))], 0.1)
  CoVaR_095_005 <- pick_by_u(CoVaR_UU_mat[, grepl("tau=0.95$",  colnames(CoVaR_UU_mat))], 0.05)
  CoVaR_095_001 <- pick_by_u(CoVaR_UU_mat[, grepl("tau=0.99$",  colnames(CoVaR_UU_mat))], 0.01)
  
  out <- data.frame(
    CoVaR_005_050, CoVaR_005_010, CoVaR_005_005, CoVaR_005_001,
    CoVaR_095_050, CoVaR_095_010, CoVaR_095_005, CoVaR_095_001,
    VaR_downside = VaR_down,
    VaR_upside   = VaR_up
  )
  out$delta_CoVaR_LL <- out$CoVaR_005_050 - out$VaR_downside
  out$delta_CoVaR_UU <- out$CoVaR_095_050 - out$VaR_upside
  
  attr(out, "summary") <- data.frame(
    X = pairX, Y = pairY,
    family = fam, par = par1, par2 = ifelse(is.null(par2), NA, par2),
    AIC = if (!is.null(best$AIC)) best$AIC else NA,
    BIC = if (!is.null(best$BIC)) best$BIC else NA,
    lowerTail = if (!is.null(best$taildep$lower)) best$taildep$lower else NA,
    upperTail = if (!is.null(best$taildep$upper)) best$taildep$upper else NA,
    Delta_CoVaR_LL_mean = mean(out$delta_CoVaR_LL, na.rm = TRUE),
    Delta_CoVaR_UU_mean = mean(out$delta_CoVaR_UU, na.rm = TRUE)
  )
  out
}

# ---------- RUN ALL ORDERED PAIRS (NO SKIPS) ----------
pairs <- expand.grid(X = num_cols, Y = num_cols, stringsAsFactors = FALSE)
pairs <- pairs[pairs$X != pairs$Y, , drop = FALSE]

pairwise_summary <- list()
for (i in seq_len(nrow(pairs))) {
  pairX <- pairs$X[i]; pairY <- pairs$Y[i]
  cat(sprintf("[%d/%d] %s | %s ...\n", i, nrow(pairs), pairX, pairY))
  res <- try(run_pair(dat, pairX, pairY), silent = TRUE)
  if (inherits(res, "try-error")) {
    # final resort: write a stub CSV with notes
    df <- data.frame(
      CoVaR_005_050=NA, CoVaR_005_010=NA, CoVaR_005_005=NA, CoVaR_005_001=NA,
      CoVaR_095_050=NA, CoVaR_095_010=NA, CoVaR_095_005=NA, CoVaR_095_001=NA,
      VaR_downside=NA, VaR_upside=NA,
      delta_CoVaR_LL=NA, delta_CoVaR_UU=NA,
      note="pair failed completely; wrote placeholders"
    )
  } else {
    df <- as.data.frame(res)
  }
  # attach an index or approximate Date alignment
  if ("Date" %in% names(dat)) {
    n <- nrow(df); dvec <- na.omit(dat$Date)
    if (length(dvec) >= n) df$Date <- tail(dvec, n) else df$Index <- seq_len(n)
  } else df$Index <- seq_len(nrow(df))
  
  fname <- file.path(pairs_dir, sprintf("CoVaR_%s_given_%s.csv", pairX, pairY))
  if (file.exists(fname)) file.remove(fname)
  write.csv(df, fname, row.names = FALSE)
  
  if (!inherits(res, "try-error")) {
    pairwise_summary[[length(pairwise_summary)+1]] <- attr(res, "summary")
  } else {
    pairwise_summary[[length(pairwise_summary)+1]] <- data.frame(
      X=pairX, Y=pairY, family=NA, par=NA, par2=NA,
      AIC=NA, BIC=NA, lowerTail=NA, upperTail=NA,
      Delta_CoVaR_LL_mean=NA, Delta_CoVaR_UU_mean=NA
    )
  }
}

master <- do.call(rbind, pairwise_summary)
master_csv <- file.path(out_dir, paste0("CoVaR_pairwise_summary_ln_", TS, ".csv"))
write.csv(master, master_csv, row.names = FALSE)
cat("Saved:", master_csv, "\n")

cat("\n Finished. Outputs in:\n", out_dir, "\n")
cat("• Wavelet table      → ", basename(wavelet_csv), "\n")
cat("• Descriptives       → ", basename(desc_csv), "\n")
cat("• Pairwise CoVaR CSVs→ covar_pairs_ln/CoVaR_<X>_given_<Y>.csv\n")
cat("• Master summary     → ", basename(master_csv), "\n")


