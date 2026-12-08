# APM1205 Linear Models — Concrete Compressive Strength Analysis (FA8)

**Authors:** Rachelle Erika D. Borja & Kristine Arllaine S. Daileg  
**Course:** APM1205 – Linear Models  
**Assessment:** Formative Assessment 8 — Regression Diagnostics and Multicollinearity  

---

## Repository Structure

```text
.
├── README.md
├── report/
│   ├── Borja-Daileg_LinearModels_FA8.pdf   # Rendered PDF report
│
├── code/
│   ├── Borja-Daileg_LinearModels_FA8s.R    # Standalone R script exporting all tables & figures
│   └── Borja-Daileg_LinearModels_FA8.Rmd   # Complete R Markdown source file
│   └── Borja-Daileg_LinearModels_FA8.html  # Rendered HTML report
│
├── data/
│   └── Concrete_Compressive_Strength_Dataset.xlsx  # Compiled 4-sheet UCI dataset
│
├── output/
│   ├── figures/                          # High-resolution plots (fig1 to fig10 .png)
│   └── tables/                           # Exported tables (table1 to table17 .csv & .png + all 256 & 1030 models)
└── README.md                             # Project overview, methodology, and reproduction guide
```

---

## Dataset Source

* **Dataset:** Concrete Compressive Strength Dataset ($N = 1,030$ complete observations, 8 quantitative predictors, 1 continuous response)
* **Creator:** Prof. I-Cheng Yeh (1998), Department of Information Management, Chung-Hua University
* **Repository:** UCI Machine Learning Repository
* **DOI:** [https://doi.org/10.24432/C5PK67](https://doi.org/10.24432/C5PK67)
* **URL:** [https://archive.ics.uci.edu/dataset/165/concrete+compressive+strength](https://archive.ics.uci.edu/dataset/165/concrete+compressive+strength)

---

## Continuity from Formative Assessment 7 (FA7)

In **Formative Assessment 7** (`code/Borja&Daileg_LinearModels_FA7.Rmd` and `report/Borja&Daileg_LinearModels_FA7.pdf`), exhaustive all-subsets regression across all $2^8 = 256$ candidate models and Bayesian Model Averaging across Occam's Window ($\Delta \text{BIC} \le 6$) identified and locked the parsimonious **minimum-BIC specification** ($k = 5$ predictors):

$$\text{Strength} = \beta_0 + \beta_1 \text{Cement} + \beta_2 \text{Slag} + \beta_3 \text{FlyAsh} + \beta_4 \text{Water} + \beta_5 \text{Age} + \varepsilon$$

Following FA8 instructions, this exact specification is retained without repeating subset selection and refitted on the complete dataset ($N = 1,030$).

---

## FA8 Diagnostic Methodology & Key Findings

1. **Full-Dataset Re-Estimation (Section 1):**
   * Refits the locked 5-predictor FA7 model on all $N = 1,030$ observations ($R^2 = 0.6110$, Adjusted $R^2 = 0.6091$, $\text{RSE} = 10.4452\text{ MPa}$, $F(5, 1024) = 321.63$, $p < 0.0001$).
2. **Unusual and Influential Observations (Section 2):**
   * Evaluates leverage ($h_{ii}$), externally studentized residuals ($t_i$), Bonferroni-adjusted outlier tests, Cook's Distance ($D_i$), DFFITS, DFBETAS, and COVRATIO against size-adjusted cutoffs ($2p/n$, $3p/n$, $4/(n-p)$, $2\sqrt{p/n}$, $2/\sqrt{n}$).
   * Finds $0$ statistically significant Bonferroni outliers ($p_{\text{Bonf}} < 0.05$) and a maximum Cook's distance of $D_{\max} = 0.03922$ (Observation 57, `Age = 365` days). All flagged points represent valid experimental concrete mixes and are retained.
3. **Non-Normality and Nonconstant Error Variance (Section 3):**
   * Examines Q-Q plots, kernel density plots, Shapiro–Wilk test ($W = 0.9951$, $p = 0.0020$), Residuals vs. Fitted plots, Spread-Level plots, Breusch–Pagan test ($\text{BP} = 128.55$, $p < 0.0001$), and Cook–Weisberg NCV test ($\chi^2 = 111.39$, $p < 0.0001$).
   * Compares White-adjusted `HC3` robust standard errors, Box–Cox / square-root response transformation ($\sqrt{\text{Strength}}$, $\hat{\lambda} = 0.695$, reducing $\text{BP}$ to $39.26$), and Weighted Least Squares ($w_i = 1/\hat{y}_i^2$).
4. **Diagnosing Nonlinearity (Section 4):**
   * Uses Component-Plus-Residual (CR) and CERES plots with LOWESS smoothers to detect strong monotone concavity in `Age` and isolate inter-predictor leakage in `Water`.
   * Replaces linear `Age` with $\ln(\text{Age})$ (`log(Age)`), increasing $R^2$ from $0.6110$ to $0.8140$, reducing $\text{RSE}$ from $10.4452$ to $7.2227\text{ MPa}$, and lowering $\text{BIC}$ by $759.96$ points.
5. **Collinearity Analysis and PCA (Section 5):**
   * Evaluates pairwise correlations, scatterplot matrices, VIF, and $\sqrt{\text{VIF}}$, confirming negligible collinearity in the 5-predictor FA7 model ($\text{VIF} \in [1.11, 1.75]$, condition index $\kappa = 2.312$) compared to the full 8-predictor model ($\text{VIF}$ up to $7.49$ due to volumetric closure).
   * Performs eigen-decomposition on standardized predictors (`PC1–PC3` explain $80.34\%$ of predictor variance) and demonstrates Principal Component Regression (PCR) trade-offs.

---

## Instructions to Reproduce

1. **Clone the Repository:** Run `git clone [https://github.com/arllainedaileg/Borja-Daileg_LinearModels_FA8.git](https://github.com/arllainedaileg/Borja-Daileg_LinearModels_FA8.git)` and navigate into `Borja-Daileg_LinearModels_FA8`.
2. **Install Required R Packages:** Run `install.packages(c("dplyr", "tibble", "readxl", "knitr", "car", "lmtest", "sandwich"))` in RStudio.
3. **Verify Local Data Path (Optional):** If knitting `code/Borja&Daileg_LinearModels_FA8.Rmd` from inside the `code/` subfolder, copy `data/Concrete_Data.xls` into `code/` or update `data_file <- "../data/Concrete_Data.xls"`. If missing locally, the script automatically downloads `Concrete_Data.xls` from the UCI repository.
4. **Render the Report:** Open `code/Borja&Daileg_LinearModels_FA8.Rmd` in RStudio and click **Knit -> Knit to PDF** (or **Knit to HTML**), or run `rmarkdown::render("code/Borja&Daileg_LinearModels_FA8.Rmd", output_dir = "report")`.

---

## References

* Fox, J., & Weisberg, S. (2019). *An R Companion to Applied Regression* (3rd ed.). Sage Publications.
* Kutner, M. H., Nachtsheim, C. J., Neter, J., & Li, W. (2005). *Applied Linear Statistical Models* (5th ed.). McGraw-Hill/Irwin.
* Yeh, I.-C. (1998). Modeling of strength of high-performance concrete using artificial neural networks. *Cement and Concrete Research*, 28(12), 1797–1808.
* Yeh, I.-C. (1998). *Concrete Compressive Strength* [Dataset]. UCI Machine Learning Repository. [https://doi.org/10.24432/C5PK67](https://doi.org/10.24432/C5PK67)
