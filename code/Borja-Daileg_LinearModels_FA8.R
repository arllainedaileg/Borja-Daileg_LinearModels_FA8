# ------------------------------------------------------------------------------
# APM1205 - Linear Models: Formative Assessment 8 (FA8)
# Script: Borja-Daileg_LinearModels_FA8.R
# Dataset: UCI Concrete Compressive Strength Dataset
#          (FA8/data/Concrete_Compressive_Strength_Dataset.xlsx)
# Continuity: Retains the locked 5-predictor minimum-BIC specification from FA7
#             (Strength ~ Cement + Slag + FlyAsh + Water + Age) on N = 1,030
# Output: Dedicated FA8/ folder containing data/, output/tables/ (CSV + PNG),
#         and output/figures/ (PNG)
# ------------------------------------------------------------------------------

# Cross-Platform FA8 Folder Setup (Separate from FA7)
# Uses <project_root>/FA8 if inside a project/repo root, or <home>/Downloads/FA8
resolve_fa8_project_dir <- function() {
  cwd <- normalizePath(getwd(), winslash = "/", mustWork = FALSE)
  
  if (basename(cwd) == "FA8") {
    fa8_dir <- cwd
  } else if (basename(cwd) == "FA7") {
    fa8_dir <- file.path(dirname(cwd), "FA8")
  } else if (file.exists(file.path(cwd, "data", "Concrete_Compressive_Strength_Dataset.xlsx")) &&
             !file.exists(file.path(cwd, "FA8"))) {
    fa8_dir <- file.path(cwd, "FA8")
  } else if (dir.exists(file.path(cwd, "FA8"))) {
    fa8_dir <- file.path(cwd, "FA8")
  } else {
    if (.Platform$OS.type == "windows") {
      user_home <- Sys.getenv("USERPROFILE")
      if (!nzchar(user_home)) user_home <- normalizePath("~", winslash = "/", mustWork = FALSE)
    } else {
      user_home <- Sys.getenv("HOME")
      if (!nzchar(user_home)) user_home <- path.expand("~")
    }
    fa8_dir <- file.path(user_home, "Downloads", "FA8")
  }
  
  dir.create(fa8_dir, recursive = TRUE, showWarnings = FALSE)
  setwd(fa8_dir)
  return(invisible(normalizePath(getwd(), winslash = "/", mustWork = FALSE)))
}

fa8_root <- resolve_fa8_project_dir()
cat("Active FA8 Project Directory:", fa8_root, "\n")

# Dependencies & Directory Setup inside FA8/
required_pkgs <- c(
  "dplyr", "tibble", "readxl", "writexl", "knitr",
  "car", "lmtest", "sandwich", "gridExtra", "grid"
)
for (p in required_pkgs) {
  if (!suppressWarnings(require(p, character.only = TRUE, quietly = TRUE))) {
    install.packages(p, repos = "https://cloud.r-project.org", quiet = TRUE)
    suppressWarnings(library(p, character.only = TRUE))
  }
}

dir.create(file.path("output", "figures"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path("output", "tables"),  recursive = TRUE, showWarnings = FALSE)
dir.create("data",                         recursive = TRUE, showWarnings = FALSE)

# Helper Function: Format p-values cleanly
fmt_p <- function(p) {
  ifelse(p < 0.0001, "< 0.0001", sprintf("%.4f", p))
}

# Helper Function: Export Tables as High-Resolution PNG Images
save_table_png <- function(df, filename, title = "") {
  df_clean <- df
  if (is.matrix(df_clean)) df_clean <- as.data.frame(df_clean)
  
  num_cols <- sapply(df_clean, is.numeric)
  df_clean[num_cols] <- lapply(df_clean[num_cols], function(x) {
    ifelse(
      is.na(x), "",
      ifelse(abs(x) < 0.0001 & x != 0, formatC(x, format = "e", digits = 2), round(x, 4))
    )
  })
  
  theme <- gridExtra::ttheme_default(
    core = list(
      fg_params = list(fontsize = 10, hjust = 0.5, x = 0.5),
      bg_params = list(fill = c("#f8f9fa", "#ffffff"))
    ),
    colhead = list(
      fg_params = list(fontsize = 11, fontface = "bold", col = "white"),
      bg_params = list(fill = "#2c3e50")
    )
  )
  
  table_grob <- gridExtra::tableGrob(df_clean, rows = NULL, theme = theme)
  
  if (nzchar(title)) {
    title_grob <- grid::textGrob(title, gp = grid::gpar(fontsize = 12, fontface = "bold"))
    table_grob <- gridExtra::arrangeGrob(
      table_grob,
      top = title_grob,
      padding = grid::unit(1.2, "line")
    )
  }
  
  col_widths <- vapply(seq_along(df_clean), function(j) {
    max(
      nchar(names(df_clean)[j]),
      max(nchar(as.character(df_clean[[j]])), na.rm = TRUE)
    )
  }, numeric(1))
  img_width  <- max(7.5, ncol(df_clean) * 1.55, sum(pmax(10, col_widths)) * 0.115)
  img_height <- max(2.5, (nrow(df_clean) + 2) * 0.45)
  
  png(filename, width = img_width, height = img_height, units = "in", res = 300)
  grid::grid.draw(table_grob)
  dev.off()
}

# ------------------------------------------------------------------------------
# PART 1: Model Specification and Preliminary Assessment (Tables 1-2)
# ------------------------------------------------------------------------------
fa8_xlsx_path <- file.path("data", "Concrete_Compressive_Strength_Dataset.xlsx")

dataset_candidates <- c(
  fa8_xlsx_path,
  file.path(dirname(fa8_root), "FA7", "data", "Concrete_Compressive_Strength_Dataset.xlsx"),
  file.path(path.expand("~"), "Downloads", "FA7", "data", "Concrete_Compressive_Strength_Dataset.xlsx")
)
existing_xlsx <- dataset_candidates[file.exists(dataset_candidates)][1]

if (!is.na(existing_xlsx)) {
  sheets <- excel_sheets(existing_xlsx)
  target_sheet <- if ("Full_Dataset" %in% sheets) "Full_Dataset" else 1
  raw_df <- read_excel(existing_xlsx, sheet = target_sheet)
  concrete <- as.data.frame(raw_df)[, 1:9]
  cat("Loaded dataset from:", normalizePath(existing_xlsx, winslash = "/"), "\n")
} else {
  uci_zip_url <- paste0(
    "https://", "archive.ics.uci.edu",
    "/static/public/165/concrete+compressive+strength.zip"
  )
  zip_temp <- tempfile(fileext = ".zip")
  tmp_dir  <- tempdir()
  download.file(uci_zip_url, destfile = zip_temp, mode = "wb", quiet = TRUE)
  unzip(zip_temp, files = "Concrete_Data.xls", exdir = tmp_dir)
  raw_df <- read_excel(file.path(tmp_dir, "Concrete_Data.xls"))
  unlink(c(zip_temp, file.path(tmp_dir, "Concrete_Data.xls")))
  concrete <- as.data.frame(raw_df)[, 1:9]
  cat("Local dataset not found; downloaded Concrete_Data.xls from UCI repository.\n")
}

# Standardize column names identically to FA7
colnames(concrete) <- c(
  "Cement", "Slag", "FlyAsh", "Water",
  "Superplasticizer", "CoarseAgg", "FineAgg", "Age", "Strength"
)

all_predictors <- c(
  "Cement", "Slag", "FlyAsh", "Water",
  "Superplasticizer", "CoarseAgg", "FineAgg", "Age"
)
fa7_predictors <- c("Cement", "Slag", "FlyAsh", "Water", "Age")

n_obs <- nrow(concrete)
stopifnot(n_obs == 1030, sum(is.na(concrete)) == 0)

# Save a local copy inside FA8/data/ if not already present
if (!file.exists(fa8_xlsx_path)) {
  var_dict <- data.frame(
    Variable_Code = c(
      "Strength", "Cement", "Slag", "FlyAsh",
      "Water", "Superplasticizer", "CoarseAgg", "FineAgg", "Age"
    ),
    Original_UCI_Name = c(
      "Concrete compressive strength", "Cement (component 1)",
      "Blast Furnace Slag (component 2)", "Fly Ash (component 3)",
      "Water (component 4)", "Superplasticizer (component 5)",
      "Coarse Aggregate (component 6)", "Fine Aggregate (component 7)", "Age"
    ),
    Role   = c("Response (Y)", rep("Explanatory (X)", 8)),
    Units  = c("MPa", rep("kg/m^3", 7), "Days (1-365)"),
    Source = rep("UCI Machine Learning Repository (Yeh, 1998; DOI: 10.24432/C5PK67)", 9)
  )
  write_xlsx(
    list(
      Full_Dataset        = concrete,
      Variable_Dictionary = var_dict
    ),
    path = fa8_xlsx_path
  )
  cat("Saved FA8 dataset copy to:", normalizePath(fa8_xlsx_path, winslash = "/"), "\n")
}

# Refit locked FA7 specification on the complete dataset (N = 1,030)
fa7_formula <- Strength ~ Cement + Slag + FlyAsh + Water + Age
mod_fa7     <- lm(fa7_formula, data = concrete)

sum_fa7  <- summary(mod_fa7)
coef_fa7 <- coef(sum_fa7)
ci_fa7   <- confint(mod_fa7, level = 0.95)
f_fa7    <- sum_fa7$fstatistic
p_f_fa7  <- pf(f_fa7[1], f_fa7[2], f_fa7[3], lower.tail = FALSE)

eq_str <- sprintf(
  "Strength_hat = %.4f + %.4f*Cement + %.4f*Slag + %.4f*FlyAsh - %.4f*Water + %.4f*Age",
  coef_fa7[1, 1], coef_fa7[2, 1], coef_fa7[3, 1],
  coef_fa7[4, 1], abs(coef_fa7[5, 1]), coef_fa7[6, 1]
)
cat("Estimated FA7 Regression Equation:\n  ", eq_str, "\n\n")

# Table 1: OLS Parameter Estimates for Selected FA7 Model (N = 1,030)
coef_tbl_fa7 <- data.frame(
  Term      = rownames(coef_fa7),
  Estimate  = round(coef_fa7[, 1], 4),
  Std_Error = round(coef_fa7[, 2], 4),
  CI_Low    = round(ci_fa7[, 1], 4),
  CI_High   = round(ci_fa7[, 2], 4),
  t_value   = round(coef_fa7[, 3], 3),
  p_value   = fmt_p(coef_fa7[, 4]),
  row.names = NULL
)

write.csv(coef_tbl_fa7, file.path("output", "tables", "table1_fa7_full_coefficients.csv"), row.names = FALSE)
save_table_png(
  coef_tbl_fa7,
  file.path("output", "tables", "table1_fa7_full_coefficients.png"),
  title = "Table 1: OLS Parameter Estimates for the Selected FA7 Model (N = 1,030)"
)

# Table 2: Goodness-of-Fit Summary of Selected FA7 Model (N = 1,030)
fit_tbl_fa7 <- data.frame(
  Metric = c(
    "Sample Size (N)",
    "Number of Parameters (p = k + 1)",
    "Multiple R-squared",
    "Adjusted R-squared",
    "Residual Standard Error (MPa)",
    "Residual Degrees of Freedom",
    "Overall F-statistic",
    "Overall F p-value",
    "AIC / BIC"
  ),
  Value = c(
    sprintf("%d", n_obs),
    sprintf("%d", length(coef(mod_fa7))),
    sprintf("%.4f", sum_fa7$r.squared),
    sprintf("%.4f", sum_fa7$adj.r.squared),
    sprintf("%.4f", sum_fa7$sigma),
    sprintf("%d", sum_fa7$df[2]),
    sprintf("%.2f (df1 = %d, df2 = %d)", f_fa7[1], f_fa7[2], f_fa7[3]),
    fmt_p(p_f_fa7),
    sprintf("%.2f / %.2f", AIC(mod_fa7), BIC(mod_fa7))
  )
)

write.csv(fit_tbl_fa7, file.path("output", "tables", "table2_fa7_full_fit.csv"), row.names = FALSE)
save_table_png(
  fit_tbl_fa7,
  file.path("output", "tables", "table2_fa7_full_fit.png"),
  title = "Table 2: Goodness-of-Fit Summary of the Selected FA7 Model (N = 1,030)"
)

# ------------------------------------------------------------------------------
# PART 2: Unusual and Influential Observations (Tables 3-5b, Figures 1-2)
# ------------------------------------------------------------------------------
p_mod  <- length(coef(mod_fa7))
df_res <- df.residual(mod_fa7)

# Size-adjusted thresholds
thr_hat_2p   <- 2 * p_mod / n_obs
thr_hat_3p   <- 3 * p_mod / n_obs
thr_t_3      <- 3.0
thr_cook     <- 4 / (n_obs - p_mod)
thr_dffits   <- 2 * sqrt(p_mod / n_obs)
thr_dfbetas  <- 2 / sqrt(n_obs)
thr_covratio <- 3 * p_mod / n_obs

# Compute all seven required case-level diagnostics
hat_vals   <- hatvalues(mod_fa7)
stud_res   <- rstudent(mod_fa7)
bonf_p     <- p.adjust(2 * pt(-abs(stud_res), df = df_res - 1), method = "bonferroni")
cooks_d    <- cooks.distance(mod_fa7)
dffits_val <- dffits(mod_fa7)
dfbetas_m  <- dfbetas(mod_fa7)
max_dfb    <- apply(abs(dfbetas_m), 1, max)
covrat_val <- covratio(mod_fa7)

diag_df <- concrete %>%
  mutate(
    Obs         = row_number(),
    Fitted      = fitted(mod_fa7),
    Residual    = residuals(mod_fa7),
    Hat         = hat_vals,
    Stud_Resid  = stud_res,
    Bonf_p      = bonf_p,
    Cooks_D     = cooks_d,
    DFFITS      = dffits_val,
    Max_DFBETAS = max_dfb,
    COVRATIO    = covrat_val,
    Flag_Hat2p  = Hat > thr_hat_2p,
    Flag_Hat3p  = Hat > thr_hat_3p,
    Flag_Out3   = abs(Stud_Resid) > thr_t_3,
    Flag_Bonf   = Bonf_p < 0.05,
    Flag_Cook   = Cooks_D > thr_cook,
    Flag_DFFITS = abs(DFFITS) > thr_dffits,
    Flag_DFB    = Max_DFBETAS > thr_dfbetas,
    Flag_COV    = abs(COVRATIO - 1) > thr_covratio
  )

write.csv(diag_df, file.path("output", "tables", "all_1030_case_diagnostics.csv"), row.names = FALSE)

# Table 3: Thresholds and Flagged Observation Counts
thresh_summary <- data.frame(
  Diagnostic = c(
    "Hat-values (h_ii > 2p/n)",
    "Hat-values (h_ii > 3p/n)",
    "Studentized Residuals (|t_i| > 3)",
    "Bonferroni Outlier Test (p_Bonf < 0.05)",
    "Cook's Distance (D_i > 4/(n - p))",
    "DFFITS (|DFFITS_i| > 2*sqrt(p/n))",
    "DFBETAS (max_j |DFBETAS_ij| > 2/sqrt(n))",
    "COVRATIO (|COVRATIO_i - 1| > 3p/n)"
  ),
  Threshold = c(
    sprintf("> %.5f", thr_hat_2p),
    sprintf("> %.5f", thr_hat_3p),
    "> 3.0000",
    "< 0.0500",
    sprintf("> %.5f", thr_cook),
    sprintf("> %.4f", thr_dffits),
    sprintf("> %.4f", thr_dfbetas),
    sprintf("> %.5f", thr_covratio)
  ),
  Count = c(
    sum(diag_df$Flag_Hat2p),
    sum(diag_df$Flag_Hat3p),
    sum(diag_df$Flag_Out3),
    sum(diag_df$Flag_Bonf),
    sum(diag_df$Flag_Cook),
    sum(diag_df$Flag_DFFITS),
    sum(diag_df$Flag_DFB),
    sum(diag_df$Flag_COV)
  ),
  Percent = sprintf("%.2f%%", 100 * c(
    mean(diag_df$Flag_Hat2p),
    mean(diag_df$Flag_Hat3p),
    mean(diag_df$Flag_Out3),
    mean(diag_df$Flag_Bonf),
    mean(diag_df$Flag_Cook),
    mean(diag_df$Flag_DFFITS),
    mean(diag_df$Flag_DFB),
    mean(diag_df$Flag_COV)
  ))
)

write.csv(thresh_summary, file.path("output", "tables", "table3_diagnostic_thresholds.csv"), row.names = FALSE)
save_table_png(
  thresh_summary,
  file.path("output", "tables", "table3_diagnostic_thresholds.png"),
  title = "Table 3: Case-Level Diagnostic Thresholds and Flagged Observations (N = 1,030)"
)

# Formal Bonferroni outlier test via car::outlierTest
bonf_test <- car::outlierTest(mod_fa7, n.max = 10)
print(bonf_test)

# Figure 1: 6-Panel Influence Diagnostics Grid
png(file.path("output", "figures", "fig1_influence_diagnostics_grid.png"), width = 8.0, height = 6.2, units = "in", res = 300)
par(mfrow = c(2, 3), mar = c(4.0, 4.0, 2.6, 0.8), cex.main = 0.90)

plot(
  diag_df$Obs, diag_df$Hat, type = "h", col = "#2c7bb6",
  xlab = "Observation Index", ylab = "Hat-Value (h_ii)",
  main = "Leverage (Hat-Values)"
)
abline(h = thr_hat_2p, col = "#fdae61", lty = 2, lwd = 1.5)
abline(h = thr_hat_3p, col = "#d7191c", lty = 2, lwd = 1.5)
top_h <- order(diag_df$Hat, decreasing = TRUE)[1:4]
text(diag_df$Obs[top_h], diag_df$Hat[top_h], labels = diag_df$Obs[top_h], pos = 3, cex = 0.7, col = "#d7191c")

plot(
  diag_df$Obs, diag_df$Stud_Resid, pch = 19, cex = 0.55,
  col = adjustcolor("#2c7bb6", 0.55),
  xlab = "Observation Index", ylab = "Studentized Residual (t_i)",
  main = "Studentized Residuals"
)
abline(h = c(-3, 0, 3), col = c("#d7191c", "gray40", "#d7191c"), lty = c(2, 1, 2), lwd = 1.4)
top_t <- order(abs(diag_df$Stud_Resid), decreasing = TRUE)[1:4]
text(diag_df$Obs[top_t], diag_df$Stud_Resid[top_t], labels = diag_df$Obs[top_t], pos = 3, cex = 0.7, col = "#d7191c")

plot(
  diag_df$Obs, diag_df$Cooks_D, type = "h", col = "#2c7bb6",
  xlab = "Observation Index", ylab = "Cook's Distance (D_i)",
  main = "Cook's Distance"
)
abline(h = thr_cook, col = "#d7191c", lty = 2, lwd = 1.5)
top_c <- order(diag_df$Cooks_D, decreasing = TRUE)[1:5]
text(diag_df$Obs[top_c], diag_df$Cooks_D[top_c], labels = diag_df$Obs[top_c], pos = 3, cex = 0.7, col = "#d7191c")

plot(
  diag_df$Obs, diag_df$DFFITS, type = "h", col = "#2c7bb6",
  xlab = "Observation Index", ylab = "DFFITS_i", main = "DFFITS"
)
abline(h = c(-thr_dffits, thr_dffits), col = "#d7191c", lty = 2, lwd = 1.5)
top_df <- order(abs(diag_df$DFFITS), decreasing = TRUE)[1:4]
text(diag_df$Obs[top_df], diag_df$DFFITS[top_df], labels = diag_df$Obs[top_df], pos = 3, cex = 0.7, col = "#d7191c")

plot(
  diag_df$Obs, diag_df$COVRATIO, pch = 19, cex = 0.55,
  col = adjustcolor("#2c7bb6", 0.55),
  xlab = "Observation Index", ylab = "COVRATIO_i", main = "COVRATIO"
)
abline(
  h = c(1 - thr_covratio, 1, 1 + thr_covratio),
  col = c("#d7191c", "gray40", "#d7191c"), lty = c(2, 1, 2), lwd = 1.4
)
top_cov <- order(abs(diag_df$COVRATIO - 1), decreasing = TRUE)[1:4]
text(diag_df$Obs[top_cov], diag_df$COVRATIO[top_cov], labels = diag_df$Obs[top_cov], pos = 3, cex = 0.7, col = "#d7191c")

symbols(
  diag_df$Hat, diag_df$Stud_Resid,
  circles = sqrt(diag_df$Cooks_D), inches = 0.18,
  fg = "#2c7bb6", bg = adjustcolor("#2c7bb6", 0.35),
  xlab = "Leverage (h_ii)", ylab = "Studentized Residual (t_i)",
  main = "Influence (Bubble = Cook's D)"
)
abline(v = c(thr_hat_2p, thr_hat_3p), col = c("#fdae61", "#d7191c"), lty = 2)
abline(h = c(-3, 0, 3), col = c("#d7191c", "gray40", "#d7191c"), lty = c(2, 1, 2))
text(diag_df$Hat[top_c], diag_df$Stud_Resid[top_c], labels = diag_df$Obs[top_c], cex = 0.7, col = "#d7191c")

par(mfrow = c(1, 1), cex.main = 1.0)
dev.off()

# Figure 2: DFBETAS Panel Plot Across All Six Model Parameters
png(file.path("output", "figures", "fig2_dfbetas_panel.png"), width = 8.0, height = 4.8, units = "in", res = 300)
par(mfrow = c(2, 3), mar = c(3.8, 4.0, 2.4, 0.8), cex.main = 0.92)
for (j in seq_len(ncol(dfbetas_m))) {
  term_j <- colnames(dfbetas_m)[j]
  plot(
    seq_len(n_obs), dfbetas_m[, j],
    type = "h", col = "#2c7bb6",
    xlab = "Observation Index", ylab = "DFBETAS",
    main = paste("DFBETAS:", term_j)
  )
  abline(h = c(-thr_dfbetas, thr_dfbetas), col = "#d7191c", lty = 2, lwd = 1.4)
  top_j <- order(abs(dfbetas_m[, j]), decreasing = TRUE)[1:3]
  text(top_j, dfbetas_m[top_j, j], labels = top_j, pos = 3, cex = 0.7, col = "#d7191c")
}
par(mfrow = c(1, 1), cex.main = 1.0)
dev.off()

# Table 4: Top 10 Observations Ranked by Cook's Distance
top_influential <- diag_df %>%
  arrange(desc(Cooks_D)) %>%
  slice_head(n = 10) %>%
  select(
    Obs, Cement, Slag, FlyAsh, Water, Age, Strength,
    Hat, Stud_Resid, Cooks_D, DFFITS, Max_DFBETAS, COVRATIO
  )

write.csv(top_influential, file.path("output", "tables", "table4_top10_cooks_d.csv"), row.names = FALSE)
save_table_png(
  top_influential,
  file.path("output", "tables", "table4_top10_cooks_d.png"),
  title = "Table 4: Top 10 Observations Ranked by Cook's Distance"
)

# Sensitivity refit excluding top Cook's distance points (D_i > 4/(n - p))
sens_keep <- diag_df$Cooks_D <= thr_cook
mod_sens  <- lm(fa7_formula, data = concrete[sens_keep, ])
sum_sens  <- summary(mod_sens)
coef_sens <- coef(sum_sens)

# Table 5: Sensitivity Comparison (Coefficients + Model Fit Statistics)
sens_comp <- data.frame(
  Term       = rownames(coef_fa7),
  Full_Est   = round(coef_fa7[, 1], 4),
  Full_SE    = round(coef_fa7[, 2], 4),
  Sens_Est   = round(coef_sens[, 1], 4),
  Sens_SE    = round(coef_sens[, 2], 4),
  Pct_Change = sprintf("%+.2f%%", 100 * (coef_sens[, 1] - coef_fa7[, 1]) / abs(coef_fa7[, 1])),
  row.names  = NULL
)

write.csv(sens_comp, file.path("output", "tables", "table5_sensitivity_coefficients.csv"), row.names = FALSE)
save_table_png(
  sens_comp,
  file.path("output", "tables", "table5_sensitivity_coefficients.png"),
  title = "Table 5: Sensitivity Comparison (Full N=1,030 vs. Excluding Cook's D > 4/(n-p))"
)

sens_fit_comp <- data.frame(
  Metric       = c("N Observations", "Multiple R-squared", "Adjusted R-squared", "RSE (MPa)", "Max Cook's D"),
  Full_Model   = c(
    sprintf("%d", n_obs),
    sprintf("%.4f", sum_fa7$r.squared),
    sprintf("%.4f", sum_fa7$adj.r.squared),
    sprintf("%.4f", sum_fa7$sigma),
    sprintf("%.5f", max(cooks_d))
  ),
  Trimmed_Sens = c(
    sprintf("%d", sum(sens_keep)),
    sprintf("%.4f", sum_sens$r.squared),
    sprintf("%.4f", sum_sens$adj.r.squared),
    sprintf("%.4f", sum_sens$sigma),
    sprintf("%.5f", max(cooks.distance(mod_sens)))
  )
)

write.csv(sens_fit_comp, file.path("output", "tables", "table5b_sensitivity_fit_stats.csv"), row.names = FALSE)
save_table_png(
  sens_fit_comp,
  file.path("output", "tables", "table5b_sensitivity_fit_stats.png"),
  title = "Table 5b: Model Fit Statistics Before vs. After Trimming Cook's D > 4/(n-p)"
)

# ------------------------------------------------------------------------------
# PART 3: Diagnosing Non-Normality and Heteroscedasticity (Tables 6-7, Figs 3-5)
# ------------------------------------------------------------------------------
r_st     <- diag_df$Stud_Resid
skew_val <- mean((r_st - mean(r_st))^3) / (sd(r_st)^3)
kurt_val <- mean((r_st - mean(r_st))^4) / (sd(r_st)^4) - 3
sw_test  <- shapiro.test(r_st)

bp_test  <- lmtest::bptest(mod_fa7)
ncv_test <- car::ncvTest(mod_fa7)

# Figure 3: Normality Diagnostics
png(file.path("output", "figures", "fig3_normality_diagnostics.png"), width = 8.0, height = 3.8, units = "in", res = 300)
par(mfrow = c(1, 2), mar = c(4.2, 4.2, 2.6, 1.0), cex.main = 0.88)

qqnorm(
  diag_df$Stud_Resid,
  pch = 19, cex = 0.55, col = adjustcolor("#2c7bb6", 0.5),
  xlab = "Theoretical Normal Quantiles",
  ylab = "Externally Studentized Residuals",
  main = "Normal Q-Q Plot (Studentized)"
)
qqline(diag_df$Stud_Resid, col = "#d7191c", lwd = 2)

hist(
  diag_df$Stud_Resid,
  breaks = 32, freq = FALSE,
  col = adjustcolor("#2c7bb6", 0.45), border = "white",
  xlab = "Externally Studentized Residuals",
  ylab = "Density",
  main = "Density vs. Standard Normal",
  ylim = c(0, 0.45)
)
lines(density(diag_df$Stud_Resid), col = "#1b9e77", lwd = 2)
curve(dnorm(x, mean = 0, sd = 1), add = TRUE, col = "#d7191c", lwd = 2, lty = 2)
legend(
  "topright", legend = c("Kernel Density", "Standard Normal"),
  col = c("#1b9e77", "#d7191c"), lty = c(1, 2), lwd = 2, bty = "n", cex = 0.80
)

par(mfrow = c(1, 1), cex.main = 1.0)
dev.off()

# Figure 4: Heteroscedasticity Diagnostics
png(file.path("output", "figures", "fig4_heteroscedasticity_diagnostics.png"), width = 8.0, height = 3.8, units = "in", res = 300)
par(mfrow = c(1, 2), mar = c(4.2, 4.2, 2.6, 1.0), cex.main = 0.90)

plot(
  diag_df$Fitted, diag_df$Residual,
  pch = 19, cex = 0.55, col = adjustcolor("#2c7bb6", 0.5),
  xlab = "Fitted Compressive Strength (MPa)",
  ylab = "OLS Residuals (MPa)",
  main = "Residuals vs. Fitted Values"
)
abline(h = 0, col = "#d7191c", lwd = 1.6, lty = 2)
lines(lowess(diag_df$Fitted, diag_df$Residual), col = "#1b9e77", lwd = 2.2)

sqrt_abs_stud <- sqrt(abs(diag_df$Stud_Resid))
plot(
  diag_df$Fitted, sqrt_abs_stud,
  pch = 19, cex = 0.55, col = adjustcolor("#2c7bb6", 0.5),
  xlab = "Fitted Compressive Strength (MPa)",
  ylab = expression(sqrt("|Studentized Residual|")),
  main = "Spread-Level Plot"
)
lines(lowess(diag_df$Fitted, sqrt_abs_stud), col = "#1b9e77", lwd = 2.2)

par(mfrow = c(1, 1), cex.main = 1.0)
dev.off()

# Corrective Approach 1: HC3 Robust Standard Errors
vcov_hc3 <- sandwich::vcovHC(mod_fa7, type = "HC3")
ct_hc3   <- lmtest::coeftest(mod_fa7, vcov. = vcov_hc3)

# Table 6: OLS vs. HC3 Robust Standard Errors
hc3_comp <- data.frame(
  Term     = rownames(coef_fa7),
  OLS_Est  = round(coef_fa7[, 1], 4),
  OLS_SE   = round(coef_fa7[, 2], 4),
  HC3_SE   = round(ct_hc3[, 2], 4),
  SE_Ratio = round(ct_hc3[, 2] / coef_fa7[, 2], 3),
  HC3_t    = round(ct_hc3[, 3], 3),
  HC3_p    = fmt_p(ct_hc3[, 4]),
  row.names = NULL
)

write.csv(hc3_comp, file.path("output", "tables", "table6_ols_vs_hc3.csv"), row.names = FALSE)
save_table_png(
  hc3_comp,
  file.path("output", "tables", "table6_ols_vs_hc3.png"),
  title = "Table 6: Classical OLS vs. Heteroscedasticity-Consistent (HC3) Standard Errors"
)

# Corrective Approach 2: Box-Cox & Square-Root Response Transformation
bc_obj     <- car::powerTransform(mod_fa7)
lambda_hat <- coef(bc_obj, round = FALSE)
mod_sqrt   <- lm(sqrt(Strength) ~ Cement + Slag + FlyAsh + Water + Age, data = concrete)
bp_sqrt    <- lmtest::bptest(mod_sqrt)
sw_sqrt    <- shapiro.test(rstudent(mod_sqrt))

# Corrective Approach 3: Weighted Least Squares (WLS)
w_wls   <- 1 / (pmax(fitted(mod_fa7), 5)^2)
mod_wls <- lm(fa7_formula, data = concrete, weights = w_wls)
sum_wls <- summary(mod_wls)

# Table 7: OLS (with HC3 SE) vs. WLS
wls_comp <- data.frame(
  Term    = rownames(coef_fa7),
  OLS_Est = round(coef_fa7[, 1], 4),
  HC3_SE  = round(ct_hc3[, 2], 4),
  WLS_Est = round(coef(sum_wls)[, 1], 4),
  WLS_SE  = round(coef(sum_wls)[, 2], 4),
  WLS_p   = fmt_p(coef(sum_wls)[, 4]),
  row.names = NULL
)

write.csv(wls_comp, file.path("output", "tables", "table7_ols_vs_wls.csv"), row.names = FALSE)
save_table_png(
  wls_comp,
  file.path("output", "tables", "table7_ols_vs_wls.png"),
  title = "Table 7: Comparison of OLS (with HC3 SE) and Weighted Least Squares (WLS)"
)

# Figure 5: Post-Transformation Diagnostics for sqrt(Strength)
png(file.path("output", "figures", "fig5_sqrt_transformation_diagnostics.png"), width = 8.0, height = 3.6, units = "in", res = 300)
par(mfrow = c(1, 2), mar = c(4.2, 4.2, 2.6, 1.0), cex.main = 0.88)

plot(
  fitted(mod_sqrt), residuals(mod_sqrt),
  pch = 19, cex = 0.55, col = adjustcolor("#2c7bb6", 0.5),
  xlab = "Fitted sqrt(Strength)", ylab = "Residuals",
  main = "sqrt(Strength): Residuals vs. Fitted"
)
abline(h = 0, col = "#d7191c", lwd = 1.6, lty = 2)
lines(lowess(fitted(mod_sqrt), residuals(mod_sqrt)), col = "#1b9e77", lwd = 2.2)

qqnorm(
  rstudent(mod_sqrt),
  pch = 19, cex = 0.55, col = adjustcolor("#2c7bb6", 0.5),
  main = "sqrt(Strength): Normal Q-Q Plot"
)
qqline(rstudent(mod_sqrt), col = "#d7191c", lwd = 2)

par(mfrow = c(1, 1), cex.main = 1.0)
dev.off()

# ------------------------------------------------------------------------------
# PART 4: Diagnosing Nonlinearity (Table 8, Figures 6-8)
# ------------------------------------------------------------------------------
# Figure 6: Component-Plus-Residual (CR) Plots
png(file.path("output", "figures", "fig6_cr_plots.png"), width = 8.0, height = 5.2, units = "in", res = 300)
car::crPlots(
  mod_fa7,
  layout = c(2, 3),
  pch = 19, cex = 0.5,
  col = adjustcolor("#2c7bb6", 0.45),
  col.lines = c("#d7191c", "#1b9e77"),
  lwd = 2,
  main = "Component-Plus-Residual (CR) Plots"
)
dev.off()

# Figure 7: CERES Plots
png(file.path("output", "figures", "fig7_ceres_plots.png"), width = 8.0, height = 5.2, units = "in", res = 300)
car::ceresPlots(
  mod_fa7,
  layout = c(2, 3),
  pch = 19, cex = 0.5,
  col = adjustcolor("#2c7bb6", 0.45),
  col.lines = c("#d7191c", "#1b9e77"),
  lwd = 2,
  main = "CERES Plots (Leakage-Adjusted)"
)
dev.off()

# Logarithmic Age Modification
mod_logage  <- lm(Strength ~ Cement + Slag + FlyAsh + Water + log(Age), data = concrete)
sum_logage  <- summary(mod_logage)
coef_logage <- coef(sum_logage)
bp_logage   <- lmtest::bptest(mod_logage)

# Table 8: Original FA7 vs. log(Age) Modified Model
mod_comp_nl <- data.frame(
  Metric = c(
    "Number of Predictors (k)",
    "Multiple R-squared",
    "Adjusted R-squared",
    "Residual Standard Error (MPa)",
    "AIC",
    "BIC",
    "Breusch-Pagan Statistic (p-value)",
    "Max Cook's Distance"
  ),
  Original_FA7 = c(
    "5",
    sprintf("%.4f", sum_fa7$r.squared),
    sprintf("%.4f", sum_fa7$adj.r.squared),
    sprintf("%.4f", sum_fa7$sigma),
    sprintf("%.2f", AIC(mod_fa7)),
    sprintf("%.2f", BIC(mod_fa7)),
    sprintf("%.2f (%s)", bp_test$statistic, fmt_p(bp_test$p.value)),
    sprintf("%.5f", max(cooks.distance(mod_fa7)))
  ),
  LogAge_Modified = c(
    "5",
    sprintf("%.4f", sum_logage$r.squared),
    sprintf("%.4f", sum_logage$adj.r.squared),
    sprintf("%.4f", sum_logage$sigma),
    sprintf("%.2f", AIC(mod_logage)),
    sprintf("%.2f", BIC(mod_logage)),
    sprintf("%.2f (%s)", bp_logage$statistic, fmt_p(bp_logage$p.value)),
    sprintf("%.5f", max(cooks.distance(mod_logage)))
  )
)

write.csv(mod_comp_nl, file.path("output", "tables", "table8_linear_vs_logage.csv"), row.names = FALSE)
save_table_png(
  mod_comp_nl,
  file.path("output", "tables", "table8_linear_vs_logage.png"),
  title = "Table 8: Original FA7 Model vs. Logarithmic Age Specification (N = 1,030)"
)

# Figure 8: Post-Modification Diagnostics for log(Age)
png(file.path("output", "figures", "fig8_logage_diagnostics.png"), width = 8.0, height = 3.8, units = "in", res = 300)
par(mfrow = c(1, 2), mar = c(4.2, 4.2, 2.6, 1.0), cex.main = 0.88)

plot(
  fitted(mod_logage), residuals(mod_logage),
  pch = 19, cex = 0.55, col = adjustcolor("#2c7bb6", 0.5),
  xlab = "Fitted Strength (MPa)", ylab = "Residuals (MPa)",
  main = "Modified: Residuals vs. Fitted"
)
abline(h = 0, col = "#d7191c", lwd = 1.6, lty = 2)
lines(lowess(fitted(mod_logage), residuals(mod_logage)), col = "#1b9e77", lwd = 2.2)

pr_logage <- residuals(mod_logage) + coef_logage["log(Age)", 1] * log(concrete$Age)
plot(
  log(concrete$Age), pr_logage,
  pch = 19, cex = 0.55, col = adjustcolor("#2c7bb6", 0.5),
  xlab = "log(Age) [ln(Days)]", ylab = "Component + Residual",
  main = "Partial Residual: log(Age)"
)
abline(lm(pr_logage ~ log(concrete$Age)), col = "#d7191c", lwd = 1.8, lty = 2)
lines(lowess(log(concrete$Age), pr_logage), col = "#1b9e77", lwd = 2.2)

par(mfrow = c(1, 1), cex.main = 1.0)
dev.off()

# ------------------------------------------------------------------------------
# PART 5: Collinearity Analysis and Principal Component Analysis (Tables 9-14, Figs 9-10)
# ------------------------------------------------------------------------------
X_fa7 <- concrete[, fa7_predictors]
R_fa7 <- cor(X_fa7)

# Table 9: Correlation Matrix of the Five FA7 Explanatory Variables
r_fa7_tbl <- cbind(Variable = rownames(R_fa7), as.data.frame(round(R_fa7, 4)))
write.csv(r_fa7_tbl, file.path("output", "tables", "table9_fa7_correlation_matrix.csv"), row.names = FALSE)
save_table_png(
  r_fa7_tbl,
  file.path("output", "tables", "table9_fa7_correlation_matrix.png"),
  title = "Table 9: Pearson Correlation Matrix of the Five FA7 Explanatory Variables"
)

# Figure 9: Pairwise Scatterplot Matrix Across All Eight Predictors
panel_cor <- function(x, y, digits = 2, prefix = "", cex.cor = 1.05, ...) {
  usr <- par("usr")
  on.exit(par(usr = usr))
  par(usr = c(0, 1, 0, 1))
  r <- cor(x, y)
  txt <- format(c(r, 0.123456789), digits = digits)[1]
  txt <- paste0(prefix, txt)
  col_txt <- ifelse(abs(r) >= 0.5, "#d7191c", ifelse(abs(r) >= 0.3, "#2c7bb6", "gray30"))
  text(0.5, 0.5, txt, cex = cex.cor * (0.8 + 0.6 * abs(r)), col = col_txt, font = ifelse(abs(r) >= 0.3, 2, 1))
}

panel_pts <- function(x, y, ...) {
  points(x, y, pch = 19, cex = 0.35, col = adjustcolor("#2c7bb6", 0.35))
  abline(lm(y ~ x), col = "#d7191c", lwd = 1.2)
}

png(file.path("output", "figures", "fig9_pairs_all8_predictors.png"), width = 8.0, height = 6.5, units = "in", res = 300)
pairs(
  concrete[, all_predictors],
  lower.panel = panel_pts,
  upper.panel = panel_cor,
  cex.main = 0.90,
  main = "Pairwise Relationships Among All Eight Predictors (N = 1,030)"
)
dev.off()

# Table 10: VIF and sqrt(VIF) for Selected FA7 Model (k = 5)
vif_fa7 <- car::vif(mod_fa7)
vif_fa7_tbl <- data.frame(
  Predictor = names(vif_fa7),
  VIF       = round(as.numeric(vif_fa7), 4),
  Sqrt_VIF  = round(sqrt(as.numeric(vif_fa7)), 4),
  Tolerance = round(1 / as.numeric(vif_fa7), 4),
  row.names = NULL
)

write.csv(vif_fa7_tbl, file.path("output", "tables", "table10_vif_fa7_model.csv"), row.names = FALSE)
save_table_png(
  vif_fa7_tbl,
  file.path("output", "tables", "table10_vif_fa7_model.png"),
  title = "Table 10: Variance Inflation Factors (VIF) and sqrt(VIF) for Selected FA7 Model (k = 5)"
)

# Table 11: Reference VIF Across All Eight Predictors
mod_full_1030 <- lm(
  Strength ~ Cement + Slag + FlyAsh + Water + Superplasticizer + CoarseAgg + FineAgg + Age,
  data = concrete
)
vif_full <- car::vif(mod_full_1030)
vif_full_tbl <- data.frame(
  Predictor = names(vif_full),
  VIF       = round(as.numeric(vif_full), 4),
  Sqrt_VIF  = round(sqrt(as.numeric(vif_full)), 4),
  Tolerance = round(1 / as.numeric(vif_full), 4),
  row.names = NULL
)

write.csv(vif_full_tbl, file.path("output", "tables", "table11_vif_full8_model.csv"), row.names = FALSE)
save_table_png(
  vif_full_tbl,
  file.path("output", "tables", "table11_vif_full8_model.png"),
  title = "Table 11: Reference VIF Comparison Across All Eight Predictors (N = 1,030)"
)

# PCA on Standardized FA7 Predictors
X_fa7_std <- scale(X_fa7, center = TRUE, scale = TRUE)
pca_fa7   <- prcomp(X_fa7_std, center = FALSE, scale. = FALSE)

eig_vals <- pca_fa7$sdev^2
prop_var <- eig_vals / sum(eig_vals)
cum_var  <- cumsum(prop_var)
cond_idx <- sqrt(max(eig_vals) / eig_vals)

# Table 12: PCA Eigenvalues, Explained Variance, and Condition Indices
pca_var_tbl <- data.frame(
  Component  = paste0("PC", seq_along(eig_vals)),
  Eigenvalue = round(eig_vals, 4),
  Prop_Var   = sprintf("%.2f%%", 100 * prop_var),
  Cum_Var    = sprintf("%.2f%%", 100 * cum_var),
  Cond_Index = round(cond_idx, 3),
  row.names  = NULL
)

write.csv(pca_var_tbl, file.path("output", "tables", "table12_pca_variance_summary.csv"), row.names = FALSE)
save_table_png(
  pca_var_tbl,
  file.path("output", "tables", "table12_pca_variance_summary.png"),
  title = "Table 12: Eigenvalues, Explained Variance, and Condition Indices (Standardized FA7 Predictors)"
)

# Table 13: Principal Component Loadings (Eigenvectors)
loadings_tbl <- as.data.frame(round(pca_fa7$rotation, 4))
loadings_tbl <- rownames_to_column(loadings_tbl, var = "Variable")

write.csv(loadings_tbl, file.path("output", "tables", "table13_pca_loadings.csv"), row.names = FALSE)
save_table_png(
  loadings_tbl,
  file.path("output", "tables", "table13_pca_loadings.png"),
  title = "Table 13: Eigenvectors (Principal Component Loadings) of Correlation Matrix R (FA7 Predictors)"
)

eig_all8   <- eigen(cor(concrete[, all_predictors]))$values
kappa_all8 <- sqrt(max(eig_all8) / min(eig_all8))

# Figure 10: Scree Plot and Cumulative Variance Explained
png(file.path("output", "figures", "fig10_pca_scree_cumvar.png"), width = 8.0, height = 3.8, units = "in", res = 300)
par(mfrow = c(1, 2), mar = c(4.2, 4.2, 2.6, 1.0), cex.main = 0.88)

plot(
  seq_along(eig_vals), eig_vals, type = "b", pch = 19, lwd = 2, col = "#2c7bb6",
  xaxt = "n", xlab = "Principal Component", ylab = "Eigenvalue",
  main = "Scree Plot (Correlation Matrix)", ylim = c(0, max(eig_vals) + 0.35)
)
axis(1, at = seq_along(eig_vals), labels = paste0("PC", seq_along(eig_vals)))
abline(h = 1, col = "#d7191c", lty = 2, lwd = 1.5)
text(seq_along(eig_vals), eig_vals, labels = sprintf("%.2f", eig_vals), pos = 3, cex = 0.8)

plot(
  seq_along(cum_var), 100 * cum_var, type = "b", pch = 19, lwd = 2, col = "#1b9e77",
  xaxt = "n", xlab = "Number of Components Retained", ylab = "Cumulative Variance Explained (%)",
  main = "Cumulative Variance Explained", ylim = c(0, 108)
)
axis(1, at = seq_along(cum_var), labels = 1:5)
abline(h = 80, col = "#d7191c", lty = 2, lwd = 1.5)
text(seq_along(cum_var), 100 * cum_var, labels = sprintf("%.1f%%", 100 * cum_var), pos = 3, cex = 0.8)

par(mfrow = c(1, 1), cex.main = 1.0)
dev.off()

# Principal Component Regression (PCR) Comparison (Table 14)
pc_scores_df <- as.data.frame(pca_fa7$x)
pc_scores_df$Strength <- concrete$Strength

pcr_full <- lm(Strength ~ PC1 + PC2 + PC3 + PC4 + PC5, data = pc_scores_df)
pcr_3pc  <- lm(Strength ~ PC1 + PC2 + PC3, data = pc_scores_df)

pcr_tbl <- data.frame(
  Specification = c(
    "Standardized OLS (All 5 Predictors)",
    "PCR Retaining All 5 PCs (PC1--PC5)",
    "Reduced PCR Retaining Kaiser PCs (PC1--PC3)"
  ),
  Predictors_Used = c(
    "5 Original (Scaled)",
    "5 Orthogonal PCs",
    sprintf("3 Orthogonal PCs (%.2f%% X-var)", 100 * cum_var[3])
  ),
  R2      = round(c(summary(mod_fa7)$r.squared, summary(pcr_full)$r.squared, summary(pcr_3pc)$r.squared), 4),
  Adj_R2  = round(c(summary(mod_fa7)$adj.r.squared, summary(pcr_full)$adj.r.squared, summary(pcr_3pc)$adj.r.squared), 4),
  RSE_MPa = round(c(summary(mod_fa7)$sigma, summary(pcr_full)$sigma, summary(pcr_3pc)$sigma), 4),
  Max_VIF = round(c(max(vif_fa7), max(car::vif(pcr_full)), max(car::vif(pcr_3pc))), 4),
  row.names = NULL
)

write.csv(pcr_tbl, file.path("output", "tables", "table14_ols_vs_pcr.csv"), row.names = FALSE)
save_table_png(
  pcr_tbl,
  file.path("output", "tables", "table14_ols_vs_pcr.png"),
  title = "Table 14: Comparison of Standardized OLS and Principal Component Regression (PCR)"
)

# ------------------------------------------------------------------------------
# PART 6: Console Diagnostic Summary for Verification
# ------------------------------------------------------------------------------
cat("\n=== FA8 DIAGNOSTIC SUMMARY (N = 1,030) ===\n")
cat(sprintf("FA8 Directory: %s\n", fa8_root))
cat(sprintf("Locked FA7 Model: R^2 = %.4f, Adj R^2 = %.4f, RSE = %.4f MPa\n",
            sum_fa7$r.squared, sum_fa7$adj.r.squared, sum_fa7$sigma))
cat(sprintf("Normality: Skewness = %.3f, Excess Kurtosis = %.3f, Shapiro-Wilk W = %.4f (p %s)\n",
            skew_val, kurt_val, sw_test$statistic, fmt_p(sw_test$p.value)))
cat(sprintf("Heteroscedasticity: Breusch-Pagan = %.2f (p %s), NCV Chi^2 = %.2f (p %s)\n",
            bp_test$statistic, fmt_p(bp_test$p.value), ncv_test$ChiSquare, fmt_p(ncv_test$p)))
cat(sprintf("Box-Cox lambda = %.3f | sqrt(Strength) BP = %.2f (p %s)\n",
            lambda_hat, bp_sqrt$statistic, fmt_p(bp_sqrt$p.value)))
cat(sprintf("log(Age) Model: R^2 = %.4f, Adj R^2 = %.4f, RSE = %.4f MPa, BP = %.2f (p %s)\n",
            sum_logage$r.squared, sum_logage$adj.r.squared, sum_logage$sigma,
            bp_logage$statistic, fmt_p(bp_logage$p.value)))
cat(sprintf("FA7 Max VIF = %.4f | Full 8-Var Max VIF = %.4f | Full 8-Var Condition Index = %.2f\n",
            max(vif_fa7), max(vif_full), kappa_all8))
cat("--------------------------------------------------------------------\n")
cat("SUCCESS: Dataset (data/Concrete_Compressive_Strength_Dataset.xlsx),\n")
cat("and output/figures/ at:\n")
cat(fa8_root, "\n")
cat("--------------------------------------------------------------------\n")