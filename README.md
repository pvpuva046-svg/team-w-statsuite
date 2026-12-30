# team-w-statsuite
# StatSuite v2.0 — Modular R Shiny Statistical Inference Application

**Course:** TPQ3783 Statistical Inference  
**Team:** TEAM W  

## Overview
**StatSuite v2.0** is a modular, interactive R Shiny web application built with `bslib` (Bootstrap 5) that unifies foundational univariate/bivariate statistical workflows (**v1.0 Suite**) with advanced multivariate inference modules (**v2.0 Suite**). The application supports both built-in demo datasets (`iris`, `mtcars`) and user-uploaded `.csv` or `.xlsx` datasets.

### Key Features
* **Data Setup & Live KPIs:** Upload custom CSV/Excel files or select built-in datasets, with live observation/variable KPI value boxes and toast notifications.
* **v1.0 Statistical Suite:**
  * Multi-variable Descriptive Statistics (Quantitative & Qualitative summaries)
  * Dynamic Visualizations (Histograms with adjustable bins & Bar Charts)
  * Automated One-Sample & Two-Sample Hypothesis Testing ($t$-test and $z$-test)
  * Correlation (Pearson/Spearman) & Simple Linear Regression with 4-panel residual diagnostics
* **v2.0 Multivariate Inference Suite:**
  * **Generic Hotelling's $T^2$:** One-sample (with optional group subsetting and customizable $\mu_0$ vector) and two-sample tests for any uploaded dataset.
  * **One-Way MANOVA:** Multivariate analysis of variance with Pillai's Trace, Wilks' Lambda, Hotelling-Lawley, and Roy's Largest Root, plus univariate follow-ups.
  * **95% Confidence Ellipses:** Interactive 2D bivariate confidence ellipse explorer.
  * **Automated Plain-English Conclusions & CSV Exports:** Decision summaries at user-defined $\alpha$ levels and downloadable `.csv` result tables.

---

## Required R Packages
Ensure **R (version 4.1 or higher)** is installed, then run the following command in your RStudio Console to install all required packages:

```r
install.packages(c(
  "shiny",
  "bslib",
  "ggplot2",
  "DT",
  "readxl"
))
```

| Package | Purpose |
| :--- | :--- |
| `shiny` | Core reactive web application framework |
| `bslib` | Modern Bootstrap 5 UI, custom theme, value boxes, cards, and dark/light mode |
| `ggplot2` | Histograms, bar charts, scatter plots, and 95% confidence ellipse plots |
| `DT` | Interactive, searchable, and sortable data tables |
| `readxl` | Reading `.xlsx` and `.xls` spreadsheet uploads |
| `tools` | Base R package used for file extension parsing (no separate install needed) |

---

## Project Directory Structure

```text
TEAM W app/
├── app.R                           # Main application driver (UI, Theme, Server, Exports)
├── README.md                       # Project documentation & setup instructions
├── GROUP_CONTRIBUTION_MATRIX.md    # Signed team contribution matrix
└── R/
    ├── _disable_autoload.R         # Ensures app.R loads packages before sourcing R/ modules
    ├── mod_data.R                  # v2.0 Data ingestion & demo dataset selector
    ├── mod_hotelling.R             # v2.0 Generic One-Sample & Two-Sample Hotelling's T²
    ├── mod_manova.R                # v2.0 One-Way MANOVA & univariate follow-ups
    ├── mod_plots.R                 # v2.0 Interactive 95% Confidence Ellipses
    ├── mod_conclusions.R           # v2.0 Automated plain-English statistical conclusions
    ├── validation_helpers.R        # v2.0 Input & significance-level (α) validation guards
    ├── module2_stats.R             # v1.0 Descriptive statistics & User Guide UI
    ├── module3_plots.R             # v1.0 Histograms & bar charts
    ├── module4_tests.R             # v1.0 One-sample & two-sample t-test / z-test
    └── module5_regression.R        # v1.0 Correlation & linear regression diagnostics
```

> **Note on `R/_disable_autoload.R`:** Keep this empty file inside `R/`. It prevents Shiny from autoloading `R/` scripts alphabetically before `app.R` attaches `bslib` and other required packages.

---

## How to Run the Application

1. Open RStudio and set your working directory to the folder containing `TEAM W app/`.
2. Run the app directly from the RStudio Console:
   ```r
   shiny::runApp("TEAM W app")
   ```
   *(Alternatively, open `TEAM W app/app.R` in RStudio and click **Run App**.)*

---

## Team Members (TEAM W)

| Role | Full Name | Matric No. |
| :--- | :--- | :--- |
| Member 1 | NUR NAJWA NAJIHAH BINTI ROSLI | 2250760 |
| Member 2 | NURUL SYAFIQA ADIELA BINTI MASRIZANI | 2250764 |
| Member 3 | MOHAMMAD SYAHMI IMAN BIN HASNAN | 2250728 |
| Member 4 | MOHAMAD HAZIQ IRFAN BIN MOHAMAD AMINI | 2250727 |
| Member 5 | PUVANAN A/L JEYAKANTAN | 2250767 |
