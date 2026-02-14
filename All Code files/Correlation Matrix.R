
# ---- File Path ----
file_path <- "C:/Users/shwet/Downloads/Returns_Data  (1).xlsx"
stopifnot(file.exists(file_path))

# ---- Install / Load Packages ----
need <- c("readxl", "corrplot", "stringr")
to_install <- setdiff(need, rownames(installed.packages()))
if (length(to_install)) install.packages(to_install, dependencies = TRUE)

library(readxl)
library(corrplot)
library(stringr)

# ---- Read Excel file ----
sheets <- excel_sheets(file_path)
sheet <- NULL
for (s in sheets) {
  df_temp <- read_excel(file_path, sheet = s, n_max = 5)
  if (any(grepl("ln", names(df_temp), ignore.case = TRUE))) {
    sheet <- s
    break
  }
}
if (is.null(sheet)) sheet <- sheets[1]
cat("Using sheet:", sheet, "\n")

dat <- read_excel(file_path, sheet = sheet)
names(dat) <- make.names(names(dat), unique = TRUE)

# ---- Select ln-return columns ----
ln_cols <- grep("ln", names(dat), ignore.case = TRUE, value = TRUE)
if (length(ln_cols) < 2) stop("Not enough ln-return columns found.")
ln_data <- dat[, ln_cols, drop = FALSE]

# ---- Convert to numeric ----
ln_data[] <- lapply(ln_data, function(x) as.numeric(as.character(x)))

# ---- Clean column names: keep only commodity names ----
clean_names <- function(nm) {
  nm <- gsub("ln", "", nm, ignore.case = TRUE)
  nm <- gsub("returns|return|\\.|_", " ", nm, ignore.case = TRUE)
  nm <- str_trim(nm)
  nm <- gsub(" +", " ", nm)  # collapse multiple spaces
  tools::toTitleCase(nm)
}
names(ln_data) <- sapply(names(ln_data), clean_names)

# ---- Compute correlation matrix ----
corr_matrix <- cor(ln_data, use = "pairwise.complete.obs")

# ---- Display in console ----
cat("\n=== Correlation Matrix (Commodity Names Only) ===\n")
print(round(corr_matrix, 3))

# ---- Plot heatmap ----
corrplot(corr_matrix, method = "color", type = "upper",
         tl.col = "black", tl.srt = 45,
         addCoef.col = "black", number.cex = 0.7,
         title = "Correlation Matrix of Commodity ln Returns",
         mar = c(0,0,2,0))

# ---- Save to file ----
out_path <- "C:/Users/shwet/Documents/Correlation_Matrix_Commodities.csv"
write.csv(round(corr_matrix, 4), out_path, row.names = TRUE)
cat("\n Correlation matrix saved at:", out_path, "\n")
