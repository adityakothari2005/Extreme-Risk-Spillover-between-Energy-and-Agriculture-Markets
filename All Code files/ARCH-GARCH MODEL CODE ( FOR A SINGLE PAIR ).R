# FAST AR(1)–GARCH(1,1) Model (Normal + t fallback)
# Series: ln returns Brent & ln returns Feeder Cattle ( ONE EXAMPLE ) 
# ---- Paths ----
file_path <- "C:/Users/shwet/Downloads/Returns_Data  (1).xlsx"
out_dir   <- "C:/Users/shwet/Documents/Brent_FeederCattle_GARCH_FAST"
stopifnot(file.exists(file_path))
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

# ---- Packages ----
need <- c("readxl","rugarch")
to_install <- setdiff(need, rownames(installed.packages()))
if (length(to_install)) install.packages(to_install, dependencies = TRUE)
library(readxl); library(rugarch)

# ---- Read data ----
dat <- read_excel(file_path)
names(dat) <- make.names(names(dat), unique = TRUE)

# ---- Detect columns flexibly ----
pairX <- grep("ln.*brent", names(dat), ignore.case=TRUE, value=TRUE)[1]
pairY <- grep("ln.*feeder.*cattle", names(dat), ignore.case=TRUE, value=TRUE)[1]

if (is.na(pairX) || is.na(pairY))
  stop("Could not find ln returns columns for Brent or Feeder Cattle.")

cat("Using columns:\n X =", pairX, "\n Y =", pairY, "\n")

x <- as.numeric(dat[[pairX]])
y <- as.numeric(dat[[pairY]])
x <- x[is.finite(x)]; y <- y[is.finite(y)]
n_obs <- min(length(x), length(y))
if (n_obs < 40) stop("Too few observations.")

# ---- Fast GARCH(1,1) fitting ----
fit_garch_fast <- function(series){
  # Try Student-t first, then normal if fails
  spec_t <- ugarchspec(
    variance.model = list(model="sGARCH", garchOrder=c(1,1)),
    mean.model     = list(armaOrder=c(1,0), include.mean=TRUE),
    distribution.model = "std"
  )
  fit <- try(ugarchfit(spec=spec_t, data=series, solver="hybrid"), silent=TRUE)
  if (!inherits(fit, "try-error")) return(fit)
  
  spec_n <- ugarchspec(
    variance.model = list(model="sGARCH", garchOrder=c(1,1)),
    mean.model     = list(armaOrder=c(1,0), include.mean=TRUE),
    distribution.model = "norm"
  )
  ugarchfit(spec=spec_n, data=series, solver="hybrid")
}

cat("\nFitting AR(1)-GARCH(1,1) for Brent...\n")
fitX <- fit_garch_fast(x)

cat("\nFitting AR(1)-GARCH(1,1) for Feeder Cattle...\n")
fitY <- fit_garch_fast(y)

# ---- Print & save summaries ----
cat("\n========== Summary:", pairX, "==========\n")
show(fitX)
cat("\n========== Summary:", pairY, "==========\n")
show(fitY)

sink(file.path(out_dir, "Summary_BRENT_FAST.txt")); show(fitX); sink()
sink(file.path(out_dir, "Summary_FEEDER_CATTLE_FAST.txt")); show(fitY); sink()

# ---- Save parameter tables ----
to_params <- function(fit, name){
  cf <- tryCatch(coef(fit), error=function(e) NULL)
  se <- tryCatch(sqrt(diag(vcov(fit))), error=function(e) rep(NA, length(cf)))
  if (is.null(cf)) return(NULL)
  data.frame(Series=name, Parameter=names(cf),
             Estimate=cf, StdError=se,
             t_value=cf/se, row.names=NULL)
}
px <- to_params(fitX, pairX)
py <- to_params(fitY, pairY)
if (!is.null(px)) write.csv(px, file.path(out_dir, "Params_BRENT_FAST.csv"), row.names=FALSE)
if (!is.null(py)) write.csv(py, file.path(out_dir, "Params_FEEDER_CATTLE_FAST.csv"), row.names=FALSE)

# ---- Save residuals ----
rx <- residuals(fitX, standardize=TRUE)
ry <- residuals(fitY, standardize=TRUE)
n  <- min(length(rx), length(ry))
write.csv(
  data.frame(Index=1:n, StdResid_BRENT=rx[1:n], StdResid_FEEDER_CATTLE=ry[1:n]),
  file.path(out_dir, "StdResiduals_BRENT_FEEDER_CATTLE_FAST.csv"), row.names=FALSE
)

cat("\n Done. Results saved in:", out_dir, "\n")

